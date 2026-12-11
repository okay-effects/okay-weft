package weft.models

import okay.effects.json.Json
import okay.scala3.*
import okay.scala3.std.*
import weft.*

/** Qwen4-35B-A3B's shape (config.json's text_config; model_type qwen4_moe): Qwen3.5's linear (Gated DeltaNet) and full
 * attention layers, a residual of `hcCount` streams mixed by hyper-connections, the full attention's indexer, a
 * per-layer embedding (PLE) from an n-gram table that stays on the disk, a mixture of experts */
final case class Qwen4Config(
    hidden: Int, layers: Int, vocab: Int, layerTypes: Vector[String], eps: Float,
    heads: Int, kvHeads: Int, headDim: Int, ropeDims: Int, ropeTheta: Float,
    linearKeyHeads: Int, linearValueHeads: Int, linearKeyDim: Int, linearValueDim: Int, convKernel: Int,
    experts: Int, expertsPerToken: Int, hcCount: Int,
    indexerHeads: Int, indexerKvHeads: Int, indexerHeadDim: Int, indexerBudget: Int, indexerCompress: Int,
    pleLayers: Vector[Int], pleDim: Int, pleConvKernel: Int, ngramSize: Int, headsPerNgram: Int,
    ngramShards: Int, ngramVocabBase: Long, vocabDivisor: Int, eos: Set[Int], ngramEos: Int,
    group: Int, bits: Int, quantized: Map[String, (Int, Int)]):
  def isLinear(i: Int): Boolean = layerTypes.lift(i).contains("linear_attention")
  /** the layers (0-based) that have a PLE: the config lists them 1-based */
  def hasPle(i: Int): Boolean = pleLayers.contains(i + 1)
  def streamDim: Int = hcCount * hidden
  def keyDim: Int = linearKeyHeads * linearKeyDim
  def valueDim: Int = linearValueHeads * linearValueDim
  def convDim: Int = keyDim * 2 + valueDim
  /** the heads of the n-gram table a token asks rows of */
  def pleHeads: Int = (ngramSize - 1) * headsPerNgram
  def pleRowWidth: Int = pleDim / pleHeads

object Qwen4Config:
  def parse(text: String): Qwen4Config =
    val j = Json.fromText(text)
    val t = j.field("text_config").getOrElse(j)
    val rope = t.field("rope_parameters").getOrElse(t)
    val q = j.field("quantization").getOrElse(sys.error("an unquantized model: MLX-quantized weights expected"))
    val headDim = t("head_dim").int
    val partial = rope.field("partial_rotary_factor").orElse(t.field("partial_rotary_factor")).map(_.double)
      .getOrElse(0.25)
    def int(k: String, d: Int) = t.field(k).map(_.int).getOrElse(d)
    val eosJson = j.field("eos_token_id").orElse(t.field("eos_token_id"))
    val eos = eosJson.map(v => scala.util.Try(v.list.map(_.int).toVector).getOrElse(Vector(v.int))).getOrElse(Vector.empty)
    Qwen4Config(t("hidden_size").int, t("num_hidden_layers").int, t("vocab_size").int,
      t("layer_types").list.map(_.string).toVector, t("rms_norm_eps").double.toFloat,
      t("num_attention_heads").int, t("num_key_value_heads").int, headDim, (headDim * partial).toInt,
      rope.field("rope_theta").orElse(t.field("rope_theta")).map(_.double).getOrElse(1e7).toFloat,
      t("linear_num_key_heads").int, t("linear_num_value_heads").int, t("linear_key_head_dim").int,
      t("linear_value_head_dim").int, int("linear_conv_kernel_dim", 4),
      t("num_experts").int, t("num_experts_per_tok").int, int("hc_count", 4),
      int("indexer_n_heads", 4), int("indexer_kv_heads", 1), int("indexer_head_dim", 256),
      int("indexer_budget", 2048), int("indexer_compress_ratio", 4),
      t.field("ple_layer_ids").map(_.list.map(_.int).toVector).getOrElse(Vector.empty),
      int("ple_embed_dim", t("hidden_size").int), int("ple_conv_kernel_size", 4), int("ngram_size", 3),
      int("heads_per_ngram", 8), int("split_ngram_parts", 128),
      t.field("ngram_vocab_size_base").map(_.double.toLong).getOrElse(10000000L),
      int("make_ngram_vocab_size_divisible_by", 512), eos.toSet, eos.headOption.getOrElse(0),
      q("group_size").int, q("bits").int,
      q.record.collect { case (k, o: Json.Obj) => k -> (o("group_size").int, o("bits").int) }.toMap)

/** THE N-GRAM TABLE'S ROWS: which rows of the table a token history asks for, on the host in exact 64-bit arithmetic
 * (mlx_vlm's `Qwen4ExpNGramEmbedding`): the history's tokens shifted (not across an eos), mixed by multipliers
 * (splitmix64 of a seed) with xor, reduced by each head's prime and moved by its offset */
object NGram:
  private val Gamma = 0x9E3779B97F4A7C15L
  private def splitmix64(v0: Long): Long =
    var v = v0 + Gamma
    v = (v ^ (v >>> 30)) * 0xBF58476D1CE4E5B9L
    v = (v ^ (v >>> 27)) * 0x94D049BB133111EBL
    v ^ (v >>> 31)

  def multipliers(unigramVocab: Int, ngramSize: Int, pleIndex: Int, seed: Int): Array[Long] =
    val half = math.max(1L, (Long.MaxValue / math.max(unigramVocab, 1)) / 2)
    val base = seed + 10007L * pleIndex
    Array.tabulate(ngramSize)(i => 2 * java.lang.Long.remainderUnsigned(splitmix64(base + Gamma * (i + 1)), half) + 1)

  private def isPrime(v: Long): Boolean =
    if v < 2 then false
    else if v % 2 == 0 then v == 2
    else
      var d = 3L
      var prime = true
      while prime && d * d <= v do
        if v % d == 0 then prime = false
        d += 2
      prime

  private def nthPrimeAfter(start: Long, count: Int): Long =
    var prime = start
    for _ <- 0 until count do
      prime += 1
      while !isPrime(prime) do prime += 1
    prime

  /** each head's table size (a prime) and its first row */
  def heads(c: Qwen4Config, pleIndex: Int): (Array[Long], Array[Long]) =
    val n = c.pleHeads
    val sizes = Array.tabulate(n)(h => nthPrimeAfter(c.ngramVocabBase - 1, pleIndex * n + h + 1))
    (sizes, sizes.scanLeft(0L)(_ + _).take(n))

  /** the table's rows of each of `ids` (fed after `previous`, the last tokens): [token][head] */
  def rows(c: Qwen4Config, pleIndex: Int, previous: Vector[Int], ids: Vector[Int]): Array[Array[Long]] =
    val eos = c.ngramEos
    val mult = multipliers(c.vocab, c.ngramSize, pleIndex, 1234)
    val (sizes, offsets) = heads(c, pleIndex)
    val history = (previous ++ ids).toArray
    val len = history.length
    // the last eos at or before each position
    val lastEos = Array.ofDim[Int](len)
    var run = -1
    for p <- 0 until len do
      if history(p) == eos then run = p
      lastEos(p) = run
    def shifted(shift: Int): Array[Long] = Array.tabulate(len) { p =>
      if shift == 0 then history(p).toLong
      else
        val segmentStart = (if p == 0 then -1 else lastEos(p - 1)) + 1
        val source = p - shift
        if p - segmentStart >= shift && source >= 0 then history(source).toLong else eos.toLong
    }
    val sh = Array.tabulate(c.ngramSize)(shifted)
    Array.tabulate(ids.length) { j =>
      val p = len - ids.length + j
      Array.tabulate(c.pleHeads) { h =>
        val ngram = h / c.headsPerNgram + 2
        var mixed = sh(0)(p) * mult(0)
        for q <- 1 until ngram do mixed ^= sh(q)(p) * mult(q)
        java.lang.Math.floorMod(mixed, sizes(h)) + offsets(h)
      }
    }

/** a PLE layer's state: the last tokens (the n-gram's context) and the short convolution's window */
final case class PleState(tokens: Vector[Int], window: Option[T])

/** a full layer's INDEXER state: the raw index key of every position [1, cap, d] (a buffer), and the keys of the
 * complete blocks [1, 1, B, d] (the mean of a block's raw keys, normed, rotated), made when a context first needs them */
final case class IndexState(raw: T, blocks: Option[T], count: Int)

/** Qwen4's state: the layers' (KV buffers, convolution windows and delta states, as Qwen3.5's), each PLE layer's and
 * each full layer's indexer */
final case class Qwen4State(base: HybridState, ple: Map[Int, PleState], index: Map[Int, IndexState],
    tail: Option[Tail] = None, draft: Option[Qwen4State] = None)

/** the streams after the last layer of the positions fed since the draft layer last read them, and their tokens: what
 * the draft layer (MTP) reads next, with the token that follows them */
final case class Tail(streams: T, ids: Vector[Int])

/** the MTP head: the draft layer's weights. It fuses a position's streams with the embedding of the token that
 * follows it, runs one full layer of its own (keys of its own), and the final mixer gives the logits of the token
 * after that one */
final case class DraftW(fcEmbed: QLinear, fcHidden: QLinear, normEmbed: T, normHidden: T, mixer: HyperW, block: Block4)

/** a hyper-connection's weights: the streams' norm (1 + w), the mixing's two projections, the injection (the weights
 * the branch's output goes back into the streams with) */
final case class HyperW(norm: T, down: QLinear, up: QLinear, inject: Option[QLinear])
final case class FullW4(q: QLinear, k: QLinear, v: QLinear, o: QLinear, qNorm: T, kNorm: T, indexQk: QLinear,
    indexQNorm: T, indexKNorm: T)
final case class Moe4(router: T, gate: QLinear, up: QLinear, down: QLinear, sGate: QLinear, sUp: QLinear,
    sDown: QLinear, sRouter: QLinear)
final case class Block4(attnHyper: HyperW, mlpHyper: HyperW, mixer: Either[LinearW, FullW4], moe: Moe4)
final case class PleW(index: Int, keyProj: QLinear, valueProj: QLinear, normKey: T, normQuery: T, normConv: T, conv: T,
    table: String, shardRows: Int, groupSize: Int, bits: Int)

/** QWEN4 AS A PROGRAM over the Tensor effect (SPEC §15): the streams `hcCount` copies of the embedding; a layer is a
 * hyper-connection, the attention (linear: Gated DeltaNet; every fourth full), the streams written back by the
 * injection weights, a second hyper-connection, the experts, written back; after the last layer a mixer, no final
 * norm. A PLE layer first adds a per-token embedding from the n-gram table (rows read from the disk by `QRows`).
 * As mlx-scala's Qwen4 and mlx_vlm's qwen4_exp compute it. Not yet here: the indexer's sparse selection past 2048
 * tokens, the MTP draft head, the hot experts. */
final class Qwen4 private (val config: Qwen4Config, val embed: QLinear, val head: QLinear, val mixer: HyperW,
    val blocks: Vector[Block4], val ples: Map[Int, PleW], val dtype: DType, val draftW: Option[DraftW] = None) extends Lm:
  import config.*
  type State = Qwen4State

  private def seq[A, R[_]](xs: Vector[A ! R]): Vector[A] ! R =
    xs.foldLeft(pure(Vector.empty[A]): Vector[A] ! R)((acc, x) => acc.flatMap(v => x.map(v :+ _)))

  private def tensors(st: HybridState): List[T] = st.layers.toList.flatMap {
    case LayerState.Kv(k, v) => List(k, v)
    case LayerState.Lin(c, d) => List(c, d) }
  private def held(st: Qwen4State): List[T] =
    tensors(st.base) ++ st.ple.values.flatMap(_.window) ++ st.index.values.flatMap(x => x.raw :: x.blocks.toList) ++
      st.tail.map(_.streams) ++ st.draft.toList.flatMap(held)
  def keep(st: Qwen4State): List[T] = held(st)
  def length(st: Qwen4State): Int = st.base.len
  /** recurrent states cannot go back: only to where they are */
  def cut(st: Qwen4State, len: Int): Option[Qwen4State] = if len == st.base.len then Some(st) else None

  private def kvTy(cap: Int) = Ty(dtype, Shape(1, kvHeads, cap, headDim))
  private def rawTy(cap: Int) = Ty(dtype, Shape(1, cap, indexerHeadDim))
  def fresh[R[_]](capacity: Int, extra: List[T] = Nil)(using In[Tensor, R], In[Throws % ShapeError, R]): Qwen4State ! R =
    val cap = (capacity + 255) / 256 * 256
    seq[LayerState, R]((0 until layers).toVector.map { i =>
      if isLinear(i) then
        for c <- Tensor.zeros[R](Ty(dtype, Shape(1, convKernel - 1, convDim)))
            d <- Tensor.zeros[R](Ty(DType.F32, Shape(1, linearValueHeads, linearValueDim, linearKeyDim)))
        yield LayerState.Lin(c, d)
      else for k <- Tensor.zeros[R](kvTy(cap)); v <- Tensor.zeros[R](kvTy(cap)) yield LayerState.Kv(k, v) })
      .flatMap { ls =>
      seq[(Int, IndexState), R]((0 until layers).filterNot(isLinear).toVector.map(i =>
        Tensor.zeros[R](rawTy(cap)).map(r => i -> IndexState(r, None, 0)))).flatMap { ix =>
        val st = Qwen4State(HybridState(ls, 0, cap),
          ples.keys.map(i => i -> PleState(Vector.fill(ngramSize - 1)(ngramEos), None)).toMap, ix.toMap)
        val withDraft: Qwen4State ! R =
          if draftW.isEmpty then pure(st)
          else
            for k <- Tensor.zeros[R](kvTy(256)); v <- Tensor.zeros[R](kvTy(256)); r <- Tensor.zeros[R](rawTy(256))
            yield st.copy(draft = Some(Qwen4State(HybridState(Vector(LayerState.Kv(k, v)), 0, 256), Map.empty,
              Map(0 -> IndexState(r, None, 0)))))
        withDraft.flatMap(st2 => Tensor.sweep[R]((held(st2) ++ extra)*).map(_ => st2)) } }

  /** room for `need` positions in the key buffers (256 at a time), what they hold copied over */
  private def ensure[R[_]](st: Qwen4State, need: Int, extra: List[T])(
      using In[Tensor, R], In[Throws % ShapeError, R]): Qwen4State ! R =
    val b = st.base
    if need <= b.cap then pure(st)
    else
      val cap = (need + 255) / 256 * 256
      def bigger(old: T): T ! R =
        for
          z <- Tensor.zeros[R](kvTy(cap))
          kept <- Tensor.slice[R](old, List(0, 0, 0, 0), List(1, kvHeads, b.len, headDim))
          grown <- if b.len == 0 then pure(z) else Tensor.sliceUpdate[R](z, kept, List(0, 0, 0, 0))
        yield grown
      def biggerRaw(old: T): T ! R =
        for
          z <- Tensor.zeros[R](rawTy(cap))
          kept <- Tensor.slice[R](old, List(0, 0, 0), List(1, b.len, indexerHeadDim))
          grown <- if b.len == 0 then pure(z) else Tensor.sliceUpdate[R](z, kept, List(0, 0, 0))
        yield grown
      for
        ls <- seq[LayerState, R](b.layers.map {
          case LayerState.Kv(k, v) => for k2 <- bigger(k); v2 <- bigger(v) yield LayerState.Kv(k2, v2)
          case l => pure(l) })
        ix <- seq[(Int, IndexState), R](st.index.toVector.map((i, x) => biggerRaw(x.raw).map(r => i -> x.copy(raw = r))))
        next = st.copy(base = HybridState(ls, b.len, cap), index = ix.toMap)
        _ <- Tensor.sweep[R]((held(next) ++ extra)*)
      yield next

  private def lin[R[_]](l: QLinear, x: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    Tensor.qmatmul[R](x, l.w, l.scales, l.biases, if l.group == 0 then group else l.group, if l.bits == 0 then bits else l.bits)
      .flatMap(y => Adapter[R](l, x, y))

  /** x [1, n, hc·H] normed per stream, in float32 inside: [1, n, hc, H] in x's type */
  private def groupNorm[R[_]](x: T, norm: T, n: Int)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    for
      xf <- Tensor.cast[R](x, DType.F32)
      xr <- Tensor.reshape[R](xf, Shape(1, n, hcCount, hidden))
      nm <- Tensor.normalize[R](xr, eps)
      w <- Tensor.reshape[R](norm, Shape(1, 1, hcCount, hidden))
      y <- Tensor.mul[R](nm, w)
      out <- Tensor.cast[R](y, x.ty.dtype)
    yield out

  /** A HYPER-CONNECTION: the streams normed per stream; a branch's input = their mean weighted by a gate computed from
   * them (down, silu(·/hc), up, sigmoid); and — with an injection — the weights the branch's output goes back into
   * the streams with (2·sigmoid(inject(streams)/hc)) */
  private def hyper[R[_]](h: HyperW, x: T, n: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Option[T]) ! R =
    val inv = 1f / hcCount
    for
      normed <- groupNorm[R](x, h.norm, n)
      flat <- Tensor.reshape[R](normed, Shape(1, n, streamDim))
      d <- lin[R](h.down, flat)
      ds <- Tensor.scale[R](d, inv)
      sd <- Tensor.silu[R](ds)
      u <- lin[R](h.up, sd)
      mix <- Tensor.sigmoid[R](u)
      mix4 <- Tensor.reshape[R](mix, Shape(1, n, hcCount, hidden))
      weighted <- Tensor.mul[R](mix4, normed)
      total <- Tensor.sum[R](weighted, 2)
      mixed <- Tensor.scale[R](total, inv)
      gate <- h.inject match
        case None => pure(None: Option[T]): Option[T] ! R
        case Some(inj) =>
          for i <- lin[R](inj, flat); s1 <- Tensor.scale[R](i, inv); sg <- Tensor.sigmoid[R](s1);
              g <- Tensor.scale[R](sg, 2f)
          yield Some(g)
    yield (mixed, gate)

  /** the branch's output [1, n, H] back into the streams [1, n, hc·H]: x + branch · gate, per stream */
  private def back[R[_]](x: T, branch: T, gate: T, n: Int)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    for
      b4 <- Tensor.reshape[R](branch, Shape(1, n, 1, hidden))
      g4 <- Tensor.reshape[R](gate, Shape(1, n, hcCount, 1))
      p <- Tensor.mul[R](b4, g4)
      pf <- Tensor.reshape[R](p, Shape(1, n, streamDim))
      out <- Tensor.add[R](x, pf)
    yield out

  /** a head's norm: centred weight (1 + w, float32), float32 inside */
  private def headNorm[R[_]](x: T, w: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    for xf <- Tensor.cast[R](x, DType.F32); y <- Tensor.rmsNorm[R](xf, w, eps); out <- Tensor.cast[R](y, x.ty.dtype)
    yield out

  private def part[R[_]](x: T, n: Int, from: Int, to: Int, h: Int, d: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    for s <- Tensor.slice[R](x, List(0, 0, from), List(1, n, to)); r <- Tensor.reshape[R](s, Shape(1, n, h, d)) yield r

  /** the linear layer on xn [1, n, H]: the convolution, the delta rule, a norm gated by sigmoid(z) in float32 */
  private def linear[R[_]](w: LinearW, xn: T, st: LayerState.Lin, n: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, LayerState.Lin) ! R =
    val inv = (1.0 / math.sqrt(linearKeyDim)).toFloat
    for
      qkv <- lin[R](w.qkv, xn)
      z0 <- lin[R](w.z, xn)
      b0 <- lin[R](w.b, xn)
      beta <- Tensor.sigmoid[R](b0)
      a0 <- lin[R](w.a, xn)
      g <- Tensor.decayGate[R](w.aLog, a0, w.dtBias)
      z <- Tensor.reshape[R](z0, Shape(1, n, linearValueHeads, linearValueDim))
      input <- Tensor.concat[R](List(st.conv, qkv), 1)
      conv <- Tensor.slice[R](input, List(0, n, 0), List(1, n + convKernel - 1, convDim))
      c0 <- Tensor.conv1d[R](input, w.conv)
      cv <- Tensor.silu[R](c0)
      q0 <- part[R](cv, n, 0, keyDim, linearKeyHeads, linearKeyDim)
      k0 <- part[R](cv, n, keyDim, 2 * keyDim, linearKeyHeads, linearKeyDim)
      v <- part[R](cv, n, 2 * keyDim, convDim, linearValueHeads, linearValueDim)
      // x · rsqrt(Σx² + 1e-6) is x normalised by its root mean square with eps 1e-6/D, over √D
      qn <- Tensor.normalize[R](q0, 1e-6f * inv * inv)
      q <- Tensor.scale[R](qn, inv * inv)
      kn <- Tensor.normalize[R](k0, 1e-6f * inv * inv)
      k <- Tensor.scale[R](kn, inv)
      r <- Tensor.deltaRule[R](q, k, v, g, beta, st.delta)
      (y, state) = r
      yn <- Tensor.rmsNorm[R](y, w.norm, eps)
      yf <- Tensor.cast[R](yn, DType.F32)
      zf <- Tensor.cast[R](z, DType.F32)
      sg <- Tensor.sigmoid[R](zf)
      gm <- Tensor.mul[R](yf, sg)
      gated <- Tensor.cast[R](gm, xn.ty.dtype)
      flat <- Tensor.reshape[R](gated, Shape(1, n, valueDim))
      out <- lin[R](w.out, flat)
    yield (out, LayerState.Lin(conv, state))

  /** the full-attention layer on xn [1, n, H] at `offset`: queries with an output gate, q and k normed per head,
   * partial RoPE, attention over the cache — causal while the context's complete blocks (of `indexerCompress`
   * tokens) number no more than the indexer's budget; past that, only the blocks the indexer scores highest and the
   * tokens of the incomplete last block */
  private def full[R[_]](w: FullW4, xn: T, kv: LayerState.Kv, ix: IndexState, offset: Int, n: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, LayerState.Kv, IndexState) ! R =
    val scale = (1.0 / math.sqrt(headDim)).toFloat
    val sparse = (offset + n) / indexerCompress > indexerBudget / indexerCompress
    for
      qx <- lin[R](w.q, xn)
      kx <- lin[R](w.k, xn)
      vx <- lin[R](w.v, xn)
      qg <- Tensor.reshape[R](qx, Shape(1, n, heads, 2 * headDim))
      q1 <- Tensor.slice[R](qg, List(0, 0, 0, 0), List(1, n, heads, headDim))
      gs <- Tensor.slice[R](qg, List(0, 0, 0, headDim), List(1, n, heads, 2 * headDim))
      gate <- Tensor.reshape[R](gs, Shape(1, n, heads * headDim))
      qnrm <- headNorm[R](q1, w.qNorm)
      qt <- Tensor.transpose[R](qnrm, 0, 2, 1, 3)
      q <- Tensor.rope[R](qt, offset, ropeTheta, ropeDims)
      kr <- Tensor.reshape[R](kx, Shape(1, n, kvHeads, headDim))
      kn <- headNorm[R](kr, w.kNorm)
      kt <- Tensor.transpose[R](kn, 0, 2, 1, 3)
      k <- Tensor.rope[R](kt, offset, ropeTheta, ropeDims)
      vr <- Tensor.reshape[R](vx, Shape(1, n, kvHeads, headDim))
      v <- Tensor.transpose[R](vr, 0, 2, 1, 3)
      kb <- Tensor.sliceUpdate[R](kv.k, k, List(0, 0, offset, 0))
      vb <- Tensor.sliceUpdate[R](kv.v, v, List(0, 0, offset, 0))
      keys <- Tensor.slice[R](kb, List(0, 0, 0, 0), List(1, kvHeads, offset + n, headDim))
      values <- Tensor.slice[R](vb, List(0, 0, 0, 0), List(1, kvHeads, offset + n, headDim))
      // the indexer's raw key of every position, kept always: a long context's blocks are made from them
      qkI <- lin[R](w.indexQk, xn)
      qk4 <- Tensor.reshape[R](qkI, Shape(1, n, indexerHeads + indexerKvHeads, indexerHeadDim))
      rawSl <- Tensor.slice[R](qk4, List(0, 0, indexerHeads, 0),
        List(1, n, indexerHeads + indexerKvHeads, indexerHeadDim))
      rawNew <- Tensor.reshape[R](rawSl, Shape(1, n, indexerHeadDim))
      raw <- Tensor.sliceUpdate[R](ix.raw, rawNew, List(0, offset, 0))
      ix1 = ix.copy(raw = raw)
      r <- if !sparse then Tensor.attention[R](q, keys, values, scale, causal = n > 1).map((_, ix1))
        else sparseAttention[R](w, q, keys, values, qk4, ix1, offset, n, scale)
      (a, ix2) = r
      at <- Tensor.transpose[R](a, 0, 2, 1, 3)
      af <- Tensor.reshape[R](at, Shape(1, n, heads * headDim))
      sg <- Tensor.sigmoid[R](gate)
      gated <- Tensor.mul[R](af, sg)
      out <- lin[R](w.o, gated)
    yield (out, LayerState.Kv(kb, vb), ix2)

  /** the keys of the complete blocks, made up to `complete` (the mean of a block's raw keys, normed, rotated at the
   * block's first position) */
  private def blockKeys[R[_]](w: FullW4, ix: IndexState, complete: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    val (ratio, d) = (indexerCompress, indexerHeadDim)
    ix.blocks match
      case Some(b) if ix.count == complete => pure(b)
      case old =>
        val from = if old.isEmpty then 0 else ix.count
        val m = complete - from
        for
          rawSlice <- Tensor.slice[R](ix.raw, List(0, from * ratio, 0), List(1, complete * ratio, d))
          r4 <- Tensor.reshape[R](rawSlice, Shape(1, m, ratio, d))
          rf <- Tensor.cast[R](r4, DType.F32)
          s <- Tensor.sum[R](rf, 2)
          mean <- Tensor.scale[R](s, 1f / ratio)
          mc <- Tensor.cast[R](mean, dtype)
          nm <- headNorm[R](mc, w.indexKNorm)
          f4 <- Tensor.reshape[R](nm, Shape(1, 1, m, d))
          fresh <- Tensor.rope[R](f4, from, ropeTheta, ropeDims, ratio.toFloat)
          all <- old.fold(pure(fresh))(o => Tensor.concat[R](List(o, fresh), 2))
        yield all

  /** attention under the sparse selection: the indexer scores each complete block for each query (relu(q · block key)
   * summed over its heads, over √d); the scores come to the host, which picks the `topk` best blocks of each query */
  private def sparseAttention[R[_]](w: FullW4, q: T, keys: T, values: T, qk4: T, ix: IndexState, offset: Int, n: Int,
      scale: Float)(using In[Tensor, R], In[Throws % ShapeError, R]): (T, IndexState) ! R =
    val (ratio, d) = (indexerCompress, indexerHeadDim)
    val len = offset + n
    val complete = len / ratio
    val topk = indexerBudget / ratio
    for
      blocks <- blockKeys[R](w, ix, complete)
      qh <- Tensor.slice[R](qk4, List(0, 0, 0, 0), List(1, n, indexerHeads, d))
      qn <- headNorm[R](qh, w.indexQNorm)
      qt <- Tensor.transpose[R](qn, 0, 2, 1, 3)
      qr <- Tensor.rope[R](qt, offset, ropeTheta, ropeDims)
      qf <- Tensor.cast[R](qr, DType.F32)
      q2 <- Tensor.reshape[R](qf, Shape(1, indexerHeads * n, d))
      bf <- Tensor.cast[R](blocks, DType.F32)
      b3 <- Tensor.reshape[R](bf, Shape(1, complete, d))
      bt <- Tensor.transpose[R](b3, 0, 2, 1)
      s0 <- Tensor.matmul[R](q2, bt)
      sr <- Tensor.relu[R](s0)
      s4 <- Tensor.reshape[R](sr, Shape(1, indexerHeads, n, complete))
      total <- Tensor.sum[R](s4, 1)
      root <- Tensor.const[R](Shape(1, 1, 1), math.sqrt(d).toFloat)
      scores <- Tensor.div[R](total, root)
      host <- Tensor.read[R](scores)
      a <-
        if n == 1 then
          // a decode step: the tokens of the best blocks and of the incomplete last block, taken from the cache
          val best = host.indices.sortBy(i => -host(i)).take(topk)
          val positions = best.flatMap(b => (0 until ratio).map(b * ratio + _)) ++ (complete * ratio until len)
          for
            at <- Tensor.ids[R](Shape(positions.length), positions*)
            ks <- Tensor.take[R](keys, at, 2)
            vs <- Tensor.take[R](values, at, 2)
            o <- Tensor.attention[R](q, ks, vs, scale, causal = false)
          yield o
        else
          // a chunk: each query sees its selection and its incomplete last block, or all its past
          val (picked, bounds) = Qwen4.selection(host, n, complete, offset, ratio, topk)
          for
            p <- Tensor.const[R](Shape(1, n, complete), picked*)
            b <- Tensor.ids[R](Shape(n, 3), bounds*)
            mask <- Tensor.blockMask[R](p, b, ratio, len)
            o <- Tensor.attentionMask[R](q, keys, values, scale, mask)
          yield o
    yield (a, ix.copy(blocks = Some(blocks), count = complete))

  /** the mixture of experts on x [1, n, H]: routed (softmax, the k largest, renormalised), plus a gated shared expert */
  private def moe[R[_]](m: Moe4, x: T, n: Int)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    val k = expertsPerToken
    def swiglu(g: QLinear, u: QLinear, d: QLinear, in: T): T ! R =
      for gg <- lin[R](g, in); uu <- lin[R](u, in); gs <- Tensor.silu[R](gg); gu <- Tensor.mul[R](gs, uu);
          o <- lin[R](d, gu)
      yield o
    def expertsOn(w: QLinear, in: T, idx: T): T ! R =
      Tensor.gatherQMatMul[R](in, w.w, w.scales, w.biases, idx, if w.group == 0 then group else w.group,
        if w.bits == 0 then bits else w.bits).flatMap(y => Adapter.experts[R](w, in, idx, y))
    for
      r3 <- Tensor.reshape[R](m.router, Shape(1, config.experts, hidden))
      rt <- Tensor.transpose[R](r3, 0, 2, 1)
      logits <- Tensor.matmul[R](x, rt)
      gates <- Tensor.softmax[R](logits)
      // LEANED ON THE HOT TIER (WEFT_EXPERT_FAVOUR = alpha): the picks from gates raised for the experts in a slot now;
      // the weights below are the model's own gates. Off (alpha 0): the picks are the gates'
      pickFrom <- if Qwen4.favour <= 0f then pure(gates) else
        Tensor.resident[R](m.gate.w, Qwen4.favour).flatMap(lean => Tensor.mul[R](gates, lean))
      inds <- Tensor.topK[R](pickFrom, k)
      s0 <- Tensor.takeAlong[R](gates, inds)
      tot <- Tensor.sum[R](s0, 2, keep = true)
      scores <- Tensor.div[R](s0, tot)
      xe <- Tensor.reshape[R](x, Shape(1, n, 1, 1, hidden))
      g <- expertsOn(m.gate, xe, inds)
      u <- expertsOn(m.up, xe, inds)
      gs <- Tensor.silu[R](g)
      gu <- Tensor.mul[R](gs, u)
      y <- expertsOn(m.down, gu, inds)
      y4 <- Tensor.reshape[R](y, Shape(1, n, k, hidden))
      sc <- Tensor.cast[R](scores, y.ty.dtype)
      sc4 <- Tensor.reshape[R](sc, Shape(1, n, k, 1))
      weighted <- Tensor.mul[R](y4, sc4)
      mixed <- Tensor.sum[R](weighted, 2)
      shared <- swiglu(m.sGate, m.sUp, m.sDown, x)
      sg0 <- lin[R](m.sRouter, x)
      sg <- Tensor.sigmoid[R](sg0)
      gatedShared <- Tensor.mul[R](sg, shared)
      out <- Tensor.add[R](mixed, gatedShared)
    yield out

  /** A LAYER'S PLE: a per-token embedding from the n-gram table (its rows read from the disk), gated into the streams
   * by their similarity to it (key · query / √H, signed square root, sigmoid), then a short dilated convolution over
   * the gated values. `ids`: the tokens of these rows */
  private def ple[R[_]](w: PleW, x: T, st: PleState, ids: Vector[Int], n: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, PleState) ! R =
    val dt = x.ty.dtype
    val rows = NGram.rows(config, w.index, st.tokens, ids)
    val keep = (pleConvKernel - 1) * ngramSize
    for
      idx <- Tensor.ids[R](Shape(n, pleHeads), rows.flatMap(_.map(_.toInt)).toSeq*)
      embT <- Tensor.qRows[R](w.table, idx, pleRowWidth, w.groupSize, w.bits, w.shardRows)
      emb <- Tensor.reshape[R](embT, Shape(1, n, pleDim))
      k0 <- lin[R](w.keyProj, emb)
      keys <- groupNorm[R](k0, w.normKey, n)
      values <- lin[R](w.valueProj, emb)
      queries <- groupNorm[R](x, w.normQuery, n)
      prod <- Tensor.mul[R](keys, queries)
      total <- Tensor.sum[R](prod, 3, keep = true)
      root <- Tensor.const[R](Shape(1, 1, 1, 1), math.sqrt(hidden).toFloat)
      rootT <- Tensor.cast[R](root, dt)
      dot <- Tensor.div[R](total, rootT)
      gate <- Tensor.signedSqrt[R](dot, 1e-6f)
      sg <- Tensor.sigmoid[R](gate)
      v4 <- Tensor.reshape[R](values, Shape(1, n, 1, hidden))
      gp <- Tensor.mul[R](sg, v4)
      gated <- Tensor.reshape[R](gp, Shape(1, n, streamDim))
      nc <- groupNorm[R](gated, w.normConv, n)
      normed <- Tensor.reshape[R](nc, Shape(1, n, streamDim))
      pad <- st.window.fold(Tensor.zeros[R](Ty(dt, Shape(1, keep, streamDim))))(pure(_))
      input <- Tensor.concat[R](List(pad, normed), 1)
      window <- Tensor.slice[R](input, List(0, n, 0), List(1, n + keep, streamDim))
      c0 <- Tensor.conv1d[R](input, w.conv, ngramSize)
      c <- Tensor.silu[R](c0)
      out <- Tensor.add[R](gated, c)
    yield (out, PleState((st.tokens ++ ids).takeRight(ngramSize - 1), Some(window)))

  /** one layer on the streams x [1, n, hc·H], its state moved on */
  private def block[R[_]](i: Int, x0: T, st: Qwen4State, ids: Vector[Int], n: Int, b: Block4, withPle: Boolean)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, LayerState, Option[PleState], Option[IndexState]) ! R =
    val offset = st.base.len
    for
      pr <- (if withPle then ples.get(i) else None) match
        case None => pure((x0, None: Option[PleState])): (T, Option[PleState]) ! R
        case Some(w) =>
          ple[R](w, x0, st.ple(i), ids, n).flatMap((o, s) => Tensor.add[R](x0, o).map(sum => (sum, Some(s))))
      x = pr._1
      mg <- hyper[R](b.attnHyper, x, n)
      branch <- b.mixer match
        case Left(w) => st.base.layers(i) match
          case l: LayerState.Lin => linear[R](w, mg._1, l, n).map((o, s) => (o, s: LayerState, None: Option[IndexState]))
          case _ => Throws.raise[ShapeError, R](ShapeError("a layer's state is not of its kind"))
        case Right(w) => st.base.layers(i) match
          case kv: LayerState.Kv =>
            full[R](w, mg._1, kv, st.index(i), offset, n).map((o, s, ix) => (o, s: LayerState, Some(ix): Option[IndexState]))
          case _ => Throws.raise[ShapeError, R](ShapeError("a layer's state is not of its kind"))
      a <- back[R](x, branch._1, mg._2.get, n)
      mg2 <- hyper[R](b.mlpHyper, a, n)
      m <- moe[R](b.moe, mg2._1, n)
      out <- back[R](a, m, mg2._2.get, n)
    yield (out, branch._2, pr._2, branch._3)

  /** the tokens `hostIds` (one chunk) fed after the state's positions: the streams after the last layer [1, n, hc·H]
   * and the state moved on */
  private def chunkStreams[R[_]](hostIds: Vector[Int], st0: Qwen4State, extra: List[T])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Qwen4State) ! R =
    val n = hostIds.length
    val offset = st0.base.len
    def layerLoop(i: Int, h: T, st: Qwen4State): (T, Qwen4State) ! R =
      if i == layers then pure((h, st))
      else
        block[R](i, h, st, hostIds, n, blocks(i), true).flatMap { (out, ls, pl, ix) =>
          val next = st.copy(base = st.base.copy(layers = st.base.layers.updated(i, ls)),
            ple = pl.fold(st.ple)(p => st.ple.updated(i, p)), index = ix.fold(st.index)(x => st.index.updated(i, x)))
          Tensor.sweep[R]((out :: held(next) ++ extra)*).flatMap(_ => layerLoop(i + 1, out, next)) }
    for
      ids <- Tensor.ids[R](Shape(1, n), hostIds*)
      st <- ensure[R](st0, offset + n, ids :: extra)
      e <- Tensor.embed[R](ids, embed.w, embed.scales, embed.biases, if embed.group == 0 then group else embed.group,
        if embed.bits == 0 then bits else embed.bits)
      streams <- Tensor.concat[R](List.fill(hcCount)(e), 2)
      _ <- Tensor.sweep[R]((streams :: held(st) ++ extra)*)
      r <- layerLoop(0, streams, st)
    yield (r._1, r._2.copy(base = r._2.base.copy(len = offset + n)))

  def step[R[_]](ids: T, st0: Qwen4State, extra: List[T] = Nil)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Qwen4State) ! R = run[R](ids, st0, extra, all = false)

  override def canVerify: Boolean = true
  override def stepAll[R[_]](ids: T, st0: Qwen4State, extra: List[T] = Nil)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Qwen4State) ! R = run[R](ids, st0, extra, all = true)

  /** the logits of the last fed position [1, 1, vocab], or (`all`) of every one [1, n, vocab] */
  private def run[R[_]](ids: T, st0: Qwen4State, extra: List[T], all: Boolean)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Qwen4State) ! R =
    require(!all || ids.shape.dims(1).value.exists(_ <= Qwen4.chunk), "guesses are verified within one chunk")
    // a long prompt goes through in chunks: the sparse selection's mask is chunk × context
    def feed(chunks: List[Vector[Int]], st: Qwen4State): (T, Qwen4State) ! R = chunks match
      case Nil => Throws.raise[ShapeError, R](ShapeError("no tokens fed"))
      case last :: Nil => chunkStreams[R](last, st, extra)
      case c :: rest =>
        chunkStreams[R](c, st, extra).flatMap((h, next) =>
          Tensor.sweep[R]((held(next) ++ extra)*).flatMap(_ => feed(rest, next)))
    for
      hostIds <- Tensor.readInts[R](ids)
      r <- feed(hostIds.grouped(Qwen4.chunk).toList, st0)
      (h, st1) = r
      n = h.shape.dims(1).value.get.toInt
      last <- if n == 1 || all then pure(h) else Tensor.slice[R](h, List(0, n - 1, 0), List(1, n, streamDim))
      mixed <- hyper[R](mixer, last, if all then n else 1)
      logits <- lin[R](head, mixed._1)
      st2 <- if draftW.isEmpty then pure(st1) else withTail[R](st0, st1, h, hostIds.grouped(Qwen4.chunk).toList)
      _ <- Tensor.sweep[R]((logits :: held(st2) ++ extra)*)
    yield (logits, st2)

  /** the draft layer reads the positions fed since it last did: `h` (the streams of the last chunk) join the tail the
   * state had. When it cannot follow (a prompt of several chunks, a tail too long), the draft layer starts again beside
   * the new positions: its keys then hold only what it reads from here on */
  private def withTail[R[_]](st0: Qwen4State, st1: Qwen4State, h: T, chunks: List[Vector[Int]])(
      using In[Tensor, R], In[Throws % ShapeError, R]): Qwen4State ! R =
    val ids = chunks.last
    st0.tail match
      case Some(t) if chunks.length == 1 && t.ids.length + ids.length <= 256 =>
        Tensor.concat[R](List(t.streams, h), 1).map(c => st1.copy(tail = Some(Tail(c, t.ids ++ ids))))
      case old if old.isEmpty && chunks.length == 1 => pure(st1.copy(tail = Some(Tail(h, ids))))
      case _ =>
        for k <- Tensor.zeros[R](kvTy(256)); v <- Tensor.zeros[R](kvTy(256)); r <- Tensor.zeros[R](rawTy(256))
        yield st1.copy(tail = Some(Tail(h, ids)), draft = Some(Qwen4State(HybridState(Vector(LayerState.Kv(k, v)), 0, 256),
          Map.empty, Map(0 -> IndexState(r, None, 0)))))


  /** THE DRAFT LAYER (MTP): the tokens likely to follow `next` (the token chosen after the state's positions, not yet
   * fed), up to `k`, and the state with the draft layer moved on over the tail. Guesses only: the trunk verifies */
  override def canDraft: Boolean = draftW.isDefined

  // ---- THE STATE ON THE DISK: the keys and values of the positions held (not the buffers' spare room), the recurrent
  // states, each layer's indexer keys, the PLE windows, the unread tail and the draft layer's own state, by name
  private def seqL[A, R[_]](xs: List[List[A] ! R]): List[A] ! R =
    xs.foldLeft(pure(List.empty[A]): List[A] ! R)((acc, x) => acc.flatMap(v => x.map(v ++ _)))

  override def snapshot[R[_]](st: Qwen4State)(using In[Tensor, R], In[Throws % ShapeError, R]):
      Option[(List[(String, T)], Map[String, String])] ! R =
    if st.base.len == 0 then pure(None) else snap[R](st, "").map(Some(_))

  private def snap[R[_]](st: Qwen4State, p: String)(using In[Tensor, R], In[Throws % ShapeError, R]):
      (List[(String, T)], Map[String, String]) ! R =
    val len = st.base.len
    val layerParts = st.base.layers.toList.zipWithIndex.map {
      case (LayerState.Kv(k, v), i) =>
        for a <- Tensor.slice[R](k, List(0, 0, 0, 0), List(1, kvHeads, len, headDim))
            b <- Tensor.slice[R](v, List(0, 0, 0, 0), List(1, kvHeads, len, headDim))
        yield List(s"${p}l$i.k" -> a, s"${p}l$i.v" -> b)
      case (LayerState.Lin(c, d), i) => pure(List(s"${p}l$i.conv" -> c, s"${p}l$i.delta" -> d)): List[(String, T)] ! R }
    val indexParts = st.index.toList.map { (i, x) =>
      Tensor.slice[R](x.raw, List(0, 0, 0), List(1, len, indexerHeadDim)).map(r =>
        List(s"${p}x$i.raw" -> r) ++ x.blocks.map(b => s"${p}x$i.blocks" -> b)) }
    val pleParts = st.ple.toList.map((i, x) => pure(x.window.toList.map(w => s"${p}p$i.window" -> w)): List[(String, T)] ! R)
    val tailParts = List(pure(st.tail.toList.map(t => s"${p}tail" -> t.streams)): List[(String, T)] ! R)
    val own = Map(s"${p}len" -> len.toString) ++
      st.index.map((i, x) => s"${p}x$i.count" -> x.count.toString) ++
      st.ple.map((i, x) => s"${p}p$i.tokens" -> x.tokens.mkString(",")) ++
      st.tail.map(t => s"${p}tail.ids" -> t.ids.mkString(","))
    val drafts: (List[(String, T)], Map[String, String]) ! R = st.draft.filter(_.base.len > 0) match
      case Some(d) => snap[R](d, "d.")
      case None => pure((Nil, Map.empty))
    for
      a <- seqL[(String, T), R](layerParts ++ indexParts ++ pleParts ++ tailParts)
      d <- drafts
    yield (a ++ d._1, own ++ d._2)

  override def restore[R[_]](named: Map[String, T], meta: Map[String, String])(
      using In[Tensor, R], In[Throws % ShapeError, R]): Option[Qwen4State] ! R =
    if !meta.contains("len") then pure(None) else rest[R](named, meta, "").map(Some(_))

  private def ints(s: String): Vector[Int] = if s.isEmpty then Vector.empty else s.split(',').map(_.toInt).toVector

  private def rest[R[_]](named: Map[String, T], meta: Map[String, String], p: String)(
      using In[Tensor, R], In[Throws % ShapeError, R]): Qwen4State ! R =
    val len = meta(s"${p}len").toInt
    val cap = (len + 255) / 256 * 256 + 256
    val n = if p.isEmpty then layers else 1
    def grown(part: T, ty: Ty, offset: List[Int]): T ! R =
      Tensor.zeros[R](ty).flatMap(z => Tensor.sliceUpdate[R](z, part, offset))
    val ls = (0 until n).toList.map { i =>
      if named.contains(s"${p}l$i.k") then
        for k <- grown(named(s"${p}l$i.k"), kvTy(cap), List(0, 0, 0, 0))
            v <- grown(named(s"${p}l$i.v"), kvTy(cap), List(0, 0, 0, 0))
        yield (LayerState.Kv(k, v): LayerState)
      else pure(LayerState.Lin(named(s"${p}l$i.conv"), named(s"${p}l$i.delta")): LayerState) }
    val ix = (0 until n).filter(i => named.contains(s"${p}x$i.raw")).toList.map { i =>
      grown(named(s"${p}x$i.raw"), rawTy(cap), List(0, 0, 0)).map(r =>
        i -> IndexState(r, named.get(s"${p}x$i.blocks"), meta(s"${p}x$i.count").toInt)) }
    val pl = ples.keys.toList.map(i => i -> PleState(ints(meta.getOrElse(s"${p}p$i.tokens", "")), named.get(s"${p}p$i.window")))
    val tail = named.get(s"${p}tail").map(t => Tail(t, ints(meta(s"${p}tail.ids"))))
    val draft: Option[Qwen4State] ! R =
      if p.nonEmpty || draftW.isEmpty then pure(None)
      else if meta.contains("d.len") then rest[R](named, meta, "d.").map(Some(_))
      else
        for k <- Tensor.zeros[R](kvTy(256)); v <- Tensor.zeros[R](kvTy(256)); r <- Tensor.zeros[R](rawTy(256))
        yield Some(Qwen4State(HybridState(Vector(LayerState.Kv(k, v)), 0, 256), Map.empty, Map(0 -> IndexState(r, None, 0))))
    for
      a <- seq[LayerState, R](ls.toVector)
      b <- seq[(Int, IndexState), R](ix.toVector)
      d <- draft
    yield Qwen4State(HybridState(a, len, cap), pl.toMap, b.toMap, tail, d)

  override def draft[R[_]](st: Qwen4State, next: Int, k: Int, extra: List[T])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (Vector[Int], Qwen4State) ! R =
    (draftW, st.tail, st.draft) match
      case (Some(dw), Some(t), Some(d0)) if k > 0 =>
        val pin = held(st) ++ extra
        def chain(i: Int, h: T, succ: Vector[Int], d: Qwen4State, committed: Qwen4State, acc: Vector[Int]):
            (Vector[Int], Qwen4State) ! R =
          for
            p <- draftPass[R](dw, h, succ, d, pin ++ held(committed))
            tk <- draftToken[R](dw, p._1, succ.length, pin ++ held(committed) ++ held(p._2))
            com = if i == 0 then p._2 else committed
            out <- if i + 1 >= k then pure((acc :+ tk._1, com))
              else chain(i + 1, tk._2, Vector(tk._1), p._2, com, acc :+ tk._1)
          yield out
        chain(0, t.streams, t.ids.tail :+ next, d0, d0, Vector.empty).map((g, d1) =>
          (g, st.copy(tail = None, draft = Some(d1))))
      case _ => pure((Vector.empty, st))

  /** the draft layer over `succ.length` positions: their streams `h` [1, m, hc·H] fused with the embeddings of the
   * tokens that follow them (the embedding normed alone, the streams normed together, each projected), one full layer
   * with keys of its own; the streams after it and the draft state moved on */
  private def draftPass[R[_]](dw: DraftW, h: T, succ: Vector[Int], d: Qwen4State, extra: List[T])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Qwen4State) ! R =
    val m = succ.length
    val offset = d.base.len
    for
      ids <- Tensor.ids[R](Shape(1, m), succ*)
      dd <- ensure[R](d, offset + m, ids :: h :: extra)
      e <- Tensor.embed[R](ids, embed.w, embed.scales, embed.biases, if embed.group == 0 then group else embed.group,
        if embed.bits == 0 then bits else embed.bits)
      ef <- Tensor.cast[R](e, DType.F32)
      en <- Tensor.normalize[R](ef, eps)
      ew <- Tensor.reshape[R](dw.normEmbed, Shape(1, 1, hidden))
      em <- Tensor.mul[R](en, ew)
      ec <- Tensor.cast[R](em, e.ty.dtype)
      pe <- lin[R](dw.fcEmbed, ec)
      hf <- Tensor.cast[R](h, DType.F32)
      hn <- Tensor.normalize[R](hf, eps)
      hw <- Tensor.reshape[R](dw.normHidden, Shape(1, 1, streamDim))
      hm <- Tensor.mul[R](hn, hw)
      hc <- Tensor.cast[R](hm, h.ty.dtype)
      hs <- Tensor.reshape[R](hc, Shape(1, m * hcCount, hidden))
      ph0 <- lin[R](dw.fcHidden, hs)
      ph <- Tensor.reshape[R](ph0, Shape(1, m, hcCount, hidden))
      pe4 <- Tensor.reshape[R](pe, Shape(1, m, 1, hidden))
      pe4s <- Tensor.concat[R](List.fill(hcCount)(pe4), 2)
      sum <- Tensor.add[R](pe4s, ph)
      x <- Tensor.reshape[R](sum, Shape(1, m, streamDim))
      _ <- Tensor.sweep[R]((x :: held(dd) ++ extra)*)
      r <- block[R](0, x, dd, Vector.empty, m, dw.block, false)
      next = dd.copy(base = HybridState(Vector(r._2), offset + m, dd.base.cap), index = Map(0 -> r._4.get))
      _ <- Tensor.sweep[R]((r._1 :: held(next) ++ extra)*)
    yield (r._1, next)

  /** the draft's choice (greedy) at the last of `m` positions' streams [1, m, hc·H]: the token, and those streams */
  private def draftToken[R[_]](dw: DraftW, out: T, m: Int, pin: List[T])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (Int, T) ! R =
    for
      last <- if m == 1 then pure(out) else Tensor.slice[R](out, List(0, m - 1, 0), List(1, m, streamDim))
      mixed <- hyper[R](dw.mixer, last, 1)
      logits <- lin[R](head, mixed._1)
      a <- Tensor.argmax[R](logits)
      _ <- Tensor.sweep[R]((a :: last :: pin)*)
      t <- Tensor.readInts[R](a)
    yield (t.head, last)

  /** B SEQUENCES, ONE TOKEN EACH (SPEC §16): the meaning is B calls of `step`. What does not belong to one sequence runs
   * on the B rows at once — the hyper-connections, the projections, the experts (one pass over the rows' picks), the
   * back-writes, the final mixer and the head — and what is a sequence's own, a row at a time: its PLE history, its
   * attention over its cache and indexer, its convolution and delta-rule state. The states come back with no MTP tail
   * (a batched step does not draft). `WEFT_QWEN4_BATCH=0`: B calls of `step` instead (the check and the fallback). */
  def stepMany[R[_]](tokens: Vector[Int], sts0: Vector[Qwen4State])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Vector[Qwen4State]) ! R =
    require(tokens.nonEmpty && tokens.length == sts0.length, "one token for each state")
    if (tokens.length == 1 && !sys.env.get("WEFT_QWEN4_BATCH").contains("force")) || sys.env.get("WEFT_QWEN4_BATCH").contains("0") then stepEach[R](tokens, sts0)
    else stepBatched[R](tokens, sts0)

  private def stepEach[R[_]](tokens: Vector[Int], sts0: Vector[Qwen4State])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Vector[Qwen4State]) ! R =
    def go(i: Int, sts: Vector[Qwen4State], outs: List[T]): (List[T], Vector[Qwen4State]) ! R =
      if i == tokens.length then pure((outs.reverse, sts))
      else
        val others = sts.patch(i, Nil, 1).toList.flatMap(held) ++ outs
        for
          ids <- Tensor.ids[R](Shape(1, 1), tokens(i))
          r <- step[R](ids, sts(i), others)
          rest <- go(i + 1, sts.updated(i, r._2), r._1 :: outs)
        yield rest
    go(0, sts0, Nil).flatMap { (outs, sts) =>
      (if outs.length == 1 then pure(outs.head) else Tensor.concat[R](outs, 1))
        .map(l => (l, sts)) }

  private def stepBatched[R[_]](tokens: Vector[Int], sts0: Vector[Qwen4State])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Vector[Qwen4State]) ! R =
    val b = tokens.length
    def heldOf(sts: Vector[Qwen4State]): List[T] = sts.toList.flatMap(held)
    /** room for one more position in every sequence's buffers */
    def roomFor(i: Int, sts: Vector[Qwen4State]): Vector[Qwen4State] ! R =
      if i == b then pure(sts)
      else ensure[R](sts(i), sts(i).base.len + 1, heldOf(sts.patch(i, Nil, 1))).flatMap(s => roomFor(i + 1, sts.updated(i, s)))
    def rowOf(t: T, r: Int, width: Int): T ! R = Tensor.slice[R](t, List(0, r, 0), List(1, r + 1, width))
    def layerLoop(i: Int, x: T, sts: Vector[Qwen4State]): (T, Vector[Qwen4State]) ! R =
      if i == layers then pure((x, sts))
      else
        val bl = blocks(i)
        for
          pr <- ples.get(i) match
            case None => pure((x, Vector.fill(b)(None: Option[PleState]))): (T, Vector[Option[PleState]]) ! R
            case Some(w) =>
              seq[(T, PleState), R]((0 until b).toVector.map(r =>
                rowOf(x, r, streamDim).flatMap(row => ple[R](w, row, sts(r).ple(i), Vector(tokens(r)), 1)))).flatMap { os =>
                for o <- Tensor.concat[R](os.map(_._1).toList, 1); sum <- Tensor.add[R](x, o)
                yield (sum, os.map(p => Some(p._2): Option[PleState])) }
          x1 = pr._1
          mg <- hyper[R](bl.attnHyper, x1, b)
          rowsOut <- seq[(T, LayerState, Option[IndexState]), R]((0 until b).toVector.map { r =>
            rowOf(mg._1, r, hidden).flatMap { mrow =>
              val st = sts(r)
              bl.mixer match
                case Left(w) => st.base.layers(i) match
                  case l: LayerState.Lin =>
                    linear[R](w, mrow, l, 1).map((o, s) => (o, s: LayerState, None: Option[IndexState]))
                  case _ => Throws.raise[ShapeError, R](ShapeError("a layer's state is not of its kind"))
                case Right(w) => st.base.layers(i) match
                  case kv: LayerState.Kv =>
                    full[R](w, mrow, kv, st.index(i), st.base.len, 1)
                      .map((o, s, ix) => (o, s: LayerState, Some(ix): Option[IndexState]))
                  case _ => Throws.raise[ShapeError, R](ShapeError("a layer's state is not of its kind")) } })
          branch <- Tensor.concat[R](rowsOut.map(_._1).toList, 1)
          a <- back[R](x1, branch, mg._2.get, b)
          mg2 <- hyper[R](bl.mlpHyper, a, b)
          m <- moe[R](bl.moe, mg2._1, b)
          out <- back[R](a, m, mg2._2.get, b)
          next = sts.indices.toVector.map { r =>
            val st = sts(r)
            st.copy(base = st.base.copy(layers = st.base.layers.updated(i, rowsOut(r)._2)),
              ple = pr._2(r).fold(st.ple)(p => st.ple.updated(i, p)),
              index = rowsOut(r)._3.fold(st.index)(ix => st.index.updated(i, ix))) }
          _ <- Tensor.sweep[R]((out :: heldOf(next))*)
          rest <- layerLoop(i + 1, out, next)
        yield rest
    for
      sts <- roomFor(0, sts0)
      ids <- Tensor.ids[R](Shape(1, b), tokens*)
      e <- Tensor.embed[R](ids, embed.w, embed.scales, embed.biases, if embed.group == 0 then group else embed.group,
        if embed.bits == 0 then bits else embed.bits)
      streams <- Tensor.concat[R](List.fill(hcCount)(e), 2)
      _ <- Tensor.sweep[R]((streams :: heldOf(sts))*)
      r <- layerLoop(0, streams, sts)
      mixed <- hyper[R](mixer, r._1, b)
      logits <- lin[R](head, mixed._1)
      done = r._2.map(s => s.copy(base = s.base.copy(len = s.base.len + 1), tail = None))
      _ <- Tensor.sweep[R]((logits :: heldOf(done))*)
    yield (logits, done)

object Qwen4:
  val P = "language_model.model."

  def load[R[_]](cfg: Qwen4Config, cat: Catalog)(using In[Tensor, R], In[Throws % ShapeError, R]): Qwen4 ! R =
    def w(name: String): T ! R =
      cat.ty(name) match
        case Some(ty) => Tensor.weight[R](name, ty)
        case None => Throws.raise[ShapeError, R](ShapeError(s"the model's files have no tensor $name"))
    /** a norm weight as the model has it: 1 + w in float32 */
    def centred(name: String): T ! R =
      cat.ty(name) match
        case Some(ty) => Tensor.centred[R](name, ty)
        case None => Throws.raise[ShapeError, R](ShapeError(s"the model's files have no tensor $name"))
    def lin(prefix: String): QLinear ! R = linBase(prefix).flatMap(l => Adapter.attach[R](cat, prefix, l))
    def linBase(prefix: String): QLinear ! R =
      val (gs, bs) = cfg.quantized.getOrElse(prefix, (cfg.group, cfg.bits))
      for a <- w(s"$prefix.weight"); b <- w(s"$prefix.scales"); c <- w(s"$prefix.biases") yield QLinear(a, b, c, None, gs, bs)
    def hyper(prefix: String, inject: Boolean): HyperW ! R =
      for
        n <- centred(s"$prefix.hc_norm.weight")
        d <- lin(s"$prefix.input_mix_weight_down")
        u <- lin(s"$prefix.input_mix_weight_up")
        i <- if inject then lin(s"$prefix.block_inject_weight").map(Some(_)) else pure(None: Option[QLinear])
      yield HyperW(n, d, u, i)
    def moe(p: String): Moe4 ! R =
      for
        r <- w(s"$p.mlp.gate.weight")
        g <- lin(s"$p.mlp.switch_mlp.gate_proj"); u <- lin(s"$p.mlp.switch_mlp.up_proj")
        d <- lin(s"$p.mlp.switch_mlp.down_proj"); sg <- lin(s"$p.mlp.shared_expert.gate_proj")
        su <- lin(s"$p.mlp.shared_expert.up_proj"); sd <- lin(s"$p.mlp.shared_expert.down_proj")
        sr <- lin(s"$p.mlp.shared_expert_gate")
      yield Moe4(r, g, u, d, sg, su, sd, sr)
    def block(i: Int): Block4 ! R = blockAt(s"${P}layers.$i", cfg.isLinear(i))
    def blockAt(p: String, linear: Boolean): Block4 ! R =
      val mixer: Either[LinearW, FullW4] ! R =
        if linear then
          val a = s"$p.linear_attn"
          for
            qkv <- lin(s"$a.in_proj_qkv"); z <- lin(s"$a.in_proj_z"); aa <- lin(s"$a.in_proj_a")
            b <- lin(s"$a.in_proj_b"); o <- lin(s"$a.out_proj"); conv <- w(s"$a.conv1d.weight")
            aLog <- w(s"$a.A_log"); dt <- w(s"$a.dt_bias"); nm <- w(s"$a.norm.weight")
          yield Left(LinearW(qkv, z, aa, b, o, conv, aLog, dt, nm))
        else
          val a = s"$p.self_attn"
          for
            q <- lin(s"$a.q_proj"); k <- lin(s"$a.k_proj"); v <- lin(s"$a.v_proj"); o <- lin(s"$a.o_proj")
            qn <- centred(s"$a.q_norm.weight"); kn <- centred(s"$a.k_norm.weight")
            iq <- lin(s"$a.indexer.index_qk_proj"); iqn <- centred(s"$a.indexer.q_layernorm.weight")
            ikn <- centred(s"$a.indexer.k_layernorm.weight")
          yield Right(FullW4(q, k, v, o, qn, kn, iq, iqn, ikn))
      for
        ah <- hyper(s"$p.attn_hyper_connection", true)
        mh <- hyper(s"$p.mlp_hyper_connection", true)
        m <- mixer
        e <- moe(p)
      yield Block4(ah, mh, m, e)
    def pleOf(i: Int): PleW ! R =
      val p = s"${P}layers.$i.ple"
      val index = cfg.pleLayers.indexOf(i + 1)
      val table = s"$p.ple_embedding.ngram_embedding.shards"
      val (gs, bs) = cfg.quantized.getOrElse(s"$table.0", (cfg.group, cfg.bits))
      val total = NGram.heads(cfg, index)._1.sum
      val shardRows = ((total + cfg.vocabDivisor - 1) / cfg.vocabDivisor * cfg.vocabDivisor / cfg.ngramShards).toInt
      for
        kp <- lin(s"$p.key_proj"); vp <- lin(s"$p.value_proj")
        nk <- centred(s"$p.norm_key.weight"); nq <- centred(s"$p.norm_query.weight")
        nc <- centred(s"$p.norm_conv.weight"); conv <- w(s"$p.conv1d.weight")
      yield PleW(index, kp, vp, nk, nq, nc, conv, table, shardRows, gs, bs)
    for
      embed <- lin(s"${P}embed_tokens")
      head <- lin("language_model.lm_head")
      mixer <- hyper(s"${P}hyper_connection_mixer", false)
      blocks <- (0 until cfg.layers).foldLeft(pure(Vector.empty[Block4]): Vector[Block4] ! R)((acc, i) =>
        acc.flatMap(v => block(i).map(v :+ _)))
      ples <- (0 until cfg.layers).filter(cfg.hasPle).foldLeft(pure(Map.empty[Int, PleW]): Map[Int, PleW] ! R)(
        (acc, i) => acc.flatMap(m => pleOf(i).map(p => m.updated(i, p))))
      draft <- if cat.ty("mtp.fc_embedding.weight").isEmpty then pure(None: Option[DraftW]) else
        for
          fe <- lin("mtp.fc_embedding"); fh <- lin("mtp.fc_hidden")
          ne <- centred("mtp.pre_fc_norm_embedding.weight"); nh <- centred("mtp.pre_fc_norm_hidden.weight")
          mx <- hyper("mtp.hyper_connection_mixer", false); b <- blockAt("mtp.layers.0", false)
        yield Some(DraftW(fe, fh, ne, nh, mx, b))
    yield new Qwen4(cfg, embed, head, mixer, blocks, ples, embed.scales.dtype, draft)

  /** the tensors the program reads from the files; the rest (the vision tower, the MTP head, the n-gram tables) are
   * not loaded: the tables stay on the disk (`TableTier`) */
  def loaded(name: String): Boolean =
    (name.startsWith("language_model.") && !name.contains(".ngram_embedding.shards.")) || name.startsWith("mtp.")

  /** the router's lean to the experts in a hot slot (WEFT_EXPERT_FAVOUR, alpha; 0: off): see `Expr.Resident` */
  val favour: Float = sys.env.get("WEFT_EXPERT_FAVOUR").flatMap(_.toFloatOption).getOrElse(0f)

  /** a prompt is fed in chunks of this many tokens */
  val chunk = 512

  /** WHAT EACH QUERY OF A CHUNK SELECTS: from the indexer's scores [n][B] (flat) of the B complete blocks, for the n
   * queries at positions offset.. — the blocks it selects [n][B] (0/1) and its bounds (end, where its incomplete last
   * block starts, whether it selects at all: only when its complete blocks outnumber `topk`, else it sees all its
   * past). A query selects the blocks scoring above its topk-th highest (ties all taken), among those it can see */
  def selection(scores: Vector[Float], n: Int, blocks: Int, offset: Int, ratio: Int, topk: Int): (Vector[Float], Vector[Int]) =
    val picked = Array.fill(n * blocks)(0f)
    val bounds = Array.ofDim[Int](n * 3)
    for j <- 0 until n do
      val end = offset + j + 1
      val visible = end / ratio
      val sparse = visible > topk
      bounds(j * 3) = end
      bounds(j * 3 + 1) = visible * ratio
      bounds(j * 3 + 2) = if sparse then 1 else 0
      if sparse then
        val row = Array.tabulate(blocks)(b => if b < visible then scores(j * blocks + b) else Float.NegativeInfinity)
        val threshold = row.sorted.apply(blocks - topk)
        for b <- 0 until blocks do if row(b) > threshold - 1e-6f then picked(j * blocks + b) = 1f
    (picked.toVector, bounds.toVector)
