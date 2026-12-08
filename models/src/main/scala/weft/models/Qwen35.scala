package weft.models

import okay.effects.json.Json
import okay.scala3.*
import okay.scala3.std.*
import weft.*

/** Qwen3.5's shape (config.json's text_config): which layers are linear, the sizes of the linear attention */
final case class Qwen35Config(
    hidden: Int, layers: Int, heads: Int, kvHeads: Int, headDim: Int, ropeDims: Int, ropeTheta: Float, eps: Float,
    interval: Int, linearKeyHeads: Int, linearValueHeads: Int, linearKeyDim: Int, linearValueDim: Int,
    convKernel: Int, group: Int, bits: Int, eos: Set[Int], tiedHead: Boolean, experts: Int):
  def keyDim: Int = linearKeyHeads * linearKeyDim
  def valueDim: Int = linearValueHeads * linearValueDim
  def convDim: Int = keyDim * 2 + valueDim
  def isLinear(i: Int): Boolean = (i + 1) % interval != 0

object Qwen35Config:
  def parse(text: String): Qwen35Config =
    val j = Json.fromText(text)
    val t = j.field("text_config").getOrElse(j)
    val rope = t.field("rope_parameters").getOrElse(t)
    val q = j.field("quantization").getOrElse(sys.error("an unquantized model: MLX-quantized weights expected"))
    val headDim = t("head_dim").int
    val partial = rope.field("partial_rotary_factor").orElse(t.field("partial_rotary_factor")).map(_.double)
      .getOrElse(0.25)
    val eos = t.field("eos_token_id").orElse(j.field("eos_token_id"))
      .map(e => scala.util.Try(Set(e.int)).getOrElse(e.list.map(_.int).toSet)).getOrElse(Set.empty)
    Qwen35Config(t("hidden_size").int, t("num_hidden_layers").int, t("num_attention_heads").int,
      t("num_key_value_heads").int, headDim, (headDim * partial).toInt,
      rope.field("rope_theta").orElse(t.field("rope_theta")).map(_.double).getOrElse(1e7).toFloat,
      t("rms_norm_eps").double.toFloat, t.field("full_attention_interval").map(_.int).getOrElse(4),
      t("linear_num_key_heads").int, t("linear_num_value_heads").int, t("linear_key_head_dim").int,
      t("linear_value_head_dim").int, t.field("linear_conv_kernel_dim").map(_.int).getOrElse(4),
      q("group_size").int, q("bits").int, eos, t.field("tie_word_embeddings").forall(_.boolean),
      t.field("num_experts").map(_.int).getOrElse(0))

/** a layer's state: a full-attention layer's key and value buffers, or a linear layer's convolution window and delta
 * state (a few kilobytes a token cheaper: it does not grow with the text) */
enum LayerState:
  case Kv(k: T, v: T)
  /** conv [1, kernel-1, convDim] (the activations' type), delta [1, Hv, Dv, Dk] (float32) */
  case Lin(conv: T, delta: T)

/** the state of Qwen3.5 as a value: `len` positions fed, `cap` positions of room in the key buffers */
final case class HybridState(layers: Vector[LayerState], len: Int, cap: Int)

/** A linear layer's weights: the projections, the convolution, the decay parameters, the norm of the output */
final case class LinearW(qkv: QLinear, z: QLinear, a: QLinear, b: QLinear, out: QLinear, conv: T, aLog: T, dtBias: T,
    norm: T)
final case class FullW(q: QLinear, k: QLinear, v: QLinear, o: QLinear, qNorm: T, kNorm: T)
final case class Block35(inNorm: T, postNorm: T, mixer: Either[LinearW, FullW], gate: QLinear, up: QLinear,
    down: QLinear)

/** QWEN3.5 AS A PROGRAM over the Tensor effect (SPEC §15): three layers in four linear attention (Gated DeltaNet: a
 * causal convolution, then the gated delta rule, a recurrence with a state that does not grow), the fourth full
 * attention with an output gate and partial RoPE; a SwiGLU MLP; quantized weights. As MLX's mlx_lm and mlx-scala
 * compute it; the delta rule is a kernel of the backend (`DeltaRule`), everything else the ordinary operations. */
final class Qwen35 private (val config: Qwen35Config, val embed: QLinear, val norm: T, val head: QLinear,
    val blocks: Vector[Block35], val dtype: DType) extends Lm:
  import config.*
  type State = HybridState

  private def seq[A, R[_]](xs: Vector[A ! R]): Vector[A] ! R =
    xs.foldLeft(pure(Vector.empty[A]): Vector[A] ! R)((acc, x) => acc.flatMap(v => x.map(v :+ _)))

  private def tensors(st: HybridState): List[T] = st.layers.toList.flatMap {
    case LayerState.Kv(k, v) => List(k, v)
    case LayerState.Lin(c, d) => List(c, d) }
  def keep(st: HybridState): List[T] = tensors(st)
  def length(st: HybridState): Int = st.len
  /** a recurrent state cannot go back: only to where it is */
  def cut(st: HybridState, len: Int): Option[HybridState] = if len == st.len then Some(st) else None

  private def kvTy(cap: Int) = Ty(dtype, Shape(1, kvHeads, cap, headDim))
  def fresh[R[_]](capacity: Int)(using In[Tensor, R], In[Throws % ShapeError, R]): HybridState ! R =
    val cap = (capacity + 255) / 256 * 256
    seq[LayerState, R]((0 until layers).toVector.map { i =>
      if isLinear(i) then
        for c <- Tensor.zeros[R](Ty(dtype, Shape(1, convKernel - 1, convDim)))
            d <- Tensor.zeros[R](Ty(DType.F32, Shape(1, linearValueHeads, linearValueDim, linearKeyDim)))
        yield LayerState.Lin(c, d)
      else for k <- Tensor.zeros[R](kvTy(cap)); v <- Tensor.zeros[R](kvTy(cap)) yield LayerState.Kv(k, v) })
      .flatMap(ls => Tensor.sweep[R](tensors(HybridState(ls, 0, cap))*).map(_ => HybridState(ls, 0, cap)))

  /** room for `need` positions in the key buffers: grown (256 at a time) with what they hold copied over */
  private def ensure[R[_]](st: HybridState, need: Int)(using In[Tensor, R], In[Throws % ShapeError, R])
      : HybridState ! R =
    if need <= st.cap then pure(st)
    else
      val cap = (need + 255) / 256 * 256
      def bigger(old: T): T ! R =
        for
          z <- Tensor.zeros[R](kvTy(cap))
          kept <- Tensor.slice[R](old, List(0, 0, 0, 0), List(1, kvHeads, st.len, headDim))
          grown <- if st.len == 0 then pure(z) else Tensor.sliceUpdate[R](z, kept, List(0, 0, 0, 0))
        yield grown
      seq[LayerState, R](st.layers.map {
        case LayerState.Kv(k, v) => for k2 <- bigger(k); v2 <- bigger(v) yield LayerState.Kv(k2, v2)
        case l => pure(l) }).flatMap { ls =>
        val next = HybridState(ls, st.len, cap)
        Tensor.sweep[R](tensors(next)*).map(_ => next) }

  private def lin[R[_]](l: QLinear, x: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    Tensor.qmatmul[R](x, l.w, l.scales, l.biases, group, bits).flatMap(y =>
      l.bias.fold(pure(y): T ! R)(b => Tensor.add[R](y, b)))

  private def part[R[_]](x: T, n: Int, from: Int, to: Int, h: Int, d: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    for s <- Tensor.slice[R](x, List(0, 0, from), List(1, n, to)); r <- Tensor.reshape[R](s, Shape(1, n, h, d)) yield r

  /** the linear attention of one layer on the normed input: its output [1, n, hidden], its new state */
  private def linear[R[_]](w: LinearW, xn: T, st: LayerState.Lin, n: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, LayerState.Lin) ! R =
    val inv = (1.0 / math.sqrt(linearKeyDim)).toFloat
    for
      qkv <- lin[R](w.qkv, xn)
      z0 <- lin[R](w.z, xn)
      z <- Tensor.reshape[R](z0, Shape(1, n, linearValueHeads, linearValueDim))
      b0 <- lin[R](w.b, xn)
      beta <- Tensor.sigmoid[R](b0)
      a0 <- lin[R](w.a, xn)
      g <- Tensor.decayGate[R](w.aLog, a0, w.dtBias)
      input <- Tensor.concat[R](List(st.conv, qkv), 1)
      conv <- Tensor.slice[R](input, List(0, n, 0), List(1, n + convKernel - 1, convDim))
      c0 <- Tensor.conv1d[R](input, w.conv)
      cv <- Tensor.silu[R](c0)
      // q and k L2-normalized, the readout scale folded in; the constants are taken at the activations' type
      q0 <- part[R](cv, n, 0, keyDim, linearKeyHeads, linearKeyDim)
      k0 <- part[R](cv, n, keyDim, 2 * keyDim, linearKeyHeads, linearKeyDim)
      v <- part[R](cv, n, 2 * keyDim, convDim, linearValueHeads, linearValueDim)
      qn <- Tensor.normalize[R](q0, 1e-6f * inv * inv)
      q <- Tensor.scale[R](qn, inv * inv)
      kn <- Tensor.normalize[R](k0, 1e-6f * inv * inv)
      k <- Tensor.scale[R](kn, inv)
      r <- Tensor.deltaRule[R](q, k, v, g, beta, st.delta)
      (y, state) = r
      yn <- Tensor.rmsNorm[R](y, w.norm, eps)
      gated <- Tensor.siluGate[R](y, z, yn)
      flat <- Tensor.reshape[R](gated, Shape(1, n, valueDim))
      out <- lin[R](w.out, flat)
    yield (out, LayerState.Lin(conv, state))

  /** the full attention of one layer (an output gate, partial RoPE): its output, the layer's new buffers */
  private def full[R[_]](w: FullW, xn: T, kBuf: T, vBuf: T, offset: Int, n: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, LayerState.Kv) ! R =
    val scale = (1.0 / math.sqrt(headDim)).toFloat
    for
      qx <- lin[R](w.q, xn)
      qg <- Tensor.reshape[R](qx, Shape(1, n, heads, 2 * headDim))
      q1 <- Tensor.slice[R](qg, List(0, 0, 0, 0), List(1, n, heads, headDim))
      gs <- Tensor.slice[R](qg, List(0, 0, 0, headDim), List(1, n, heads, 2 * headDim))
      gate <- Tensor.reshape[R](gs, Shape(1, n, heads * headDim))
      qnrm <- Tensor.rmsNorm[R](q1, w.qNorm, eps)
      qt <- Tensor.transpose[R](qnrm, 0, 2, 1, 3)
      q <- Tensor.rope[R](qt, offset, ropeTheta, ropeDims)
      kx <- lin[R](w.k, xn)
      kr <- Tensor.reshape[R](kx, Shape(1, n, kvHeads, headDim))
      kn <- Tensor.rmsNorm[R](kr, w.kNorm, eps)
      kt <- Tensor.transpose[R](kn, 0, 2, 1, 3)
      k <- Tensor.rope[R](kt, offset, ropeTheta, ropeDims)
      vx <- lin[R](w.v, xn)
      vr <- Tensor.reshape[R](vx, Shape(1, n, kvHeads, headDim))
      v <- Tensor.transpose[R](vr, 0, 2, 1, 3)
      kb <- Tensor.sliceUpdate[R](kBuf, k, List(0, 0, offset, 0))
      vb <- Tensor.sliceUpdate[R](vBuf, v, List(0, 0, offset, 0))
      keys <- Tensor.slice[R](kb, List(0, 0, 0, 0), List(1, kvHeads, offset + n, headDim))
      values <- Tensor.slice[R](vb, List(0, 0, 0, 0), List(1, kvHeads, offset + n, headDim))
      a <- Tensor.attention[R](q, keys, values, scale, causal = n > 1)
      at <- Tensor.transpose[R](a, 0, 2, 1, 3)
      af <- Tensor.reshape[R](at, Shape(1, n, heads * headDim))
      sg <- Tensor.sigmoid[R](gate)
      gated <- Tensor.mul[R](af, sg)
      o <- lin[R](w.o, gated)
    yield (o, LayerState.Kv(kb, vb))

  private def block[R[_]](b: Block35, x: T, ls: LayerState, offset: Int, n: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, LayerState) ! R =
    for
      xn <- Tensor.rmsNorm[R](x, b.inNorm, eps)
      mixed <- (b.mixer, ls) match
        case (Left(w), l: LayerState.Lin) => linear[R](w, xn, l, n).map((o, s) => (o, s: LayerState))
        case (Right(w), LayerState.Kv(k, v)) => full[R](w, xn, k, v, offset, n).map((o, s) => (o, s: LayerState))
        case _ => Throws.raise[ShapeError, R](ShapeError("a layer's state is not of its kind"))
      h <- Tensor.add[R](x, mixed._1)
      m <- Tensor.rmsNorm[R](h, b.postNorm, eps)
      g <- lin[R](b.gate, m)
      u <- lin[R](b.up, m)
      gs <- Tensor.silu[R](g)
      gu <- Tensor.mul[R](gs, u)
      d <- lin[R](b.down, gu)
      out <- Tensor.add[R](h, d)
    yield (out, mixed._2)

  def step[R[_]](ids: T, st0: HybridState)(using In[Tensor, R], In[Throws % ShapeError, R]): (T, HybridState) ! R =
    val n = ids.shape.dims(1).value.get.toInt
    val offset = st0.len
    def layerLoop(i: Int, h: T, st: HybridState): (T, HybridState) ! R =
      if i == layers then pure((h, st))
      else
        block[R](blocks(i), h, st.layers(i), offset, n).flatMap { (out, ls) =>
          val next = st.copy(layers = st.layers.updated(i, ls))
          Tensor.sweep[R]((out :: tensors(next))*).flatMap(_ => layerLoop(i + 1, out, next)) }
    for
      st <- ensure[R](st0, offset + n)
      e <- Tensor.embed[R](ids, embed.w, embed.scales, embed.biases, group, bits)
      _ <- Tensor.sweep[R]((e :: tensors(st))*)
      r <- layerLoop(0, e, st)
      (h, st1) = r
      last <- if n == 1 then pure(h) else Tensor.slice[R](h, List(0, n - 1, 0), List(1, n, hidden))
      hn <- Tensor.rmsNorm[R](last, norm, eps)
      logits <- lin[R](head, hn)
      _ <- Tensor.sweep[R]((logits :: tensors(st1))*)
    yield (logits, st1.copy(len = offset + n))

object Qwen35:
  val P = "language_model.model."

  def load[R[_]](cfg: Qwen35Config, cat: Catalog)(using In[Tensor, R], In[Throws % ShapeError, R]): Qwen35 ! R =
    def w(name: String): T ! R =
      cat.ty(name) match
        case Some(ty) => Tensor.weight[R](name, ty)
        case None => Throws.raise[ShapeError, R](ShapeError(s"the model's files have no tensor $name"))
    def lin(prefix: String): QLinear ! R =
      for a <- w(s"$prefix.weight"); b <- w(s"$prefix.scales"); c <- w(s"$prefix.biases") yield QLinear(a, b, c, None)
    def block(i: Int): Block35 ! R =
      val p = s"${P}layers.$i"
      val mixer: Either[LinearW, FullW] ! R =
        if cfg.isLinear(i) then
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
            qn <- w(s"$a.q_norm.weight"); kn <- w(s"$a.k_norm.weight")
          yield Right(FullW(q, k, v, o, qn, kn))
      for
        inN <- w(s"$p.input_layernorm.weight"); postN <- w(s"$p.post_attention_layernorm.weight")
        m <- mixer
        g <- lin(s"$p.mlp.gate_proj"); u <- lin(s"$p.mlp.up_proj"); d <- lin(s"$p.mlp.down_proj")
      yield Block35(inN, postN, m, g, u, d)
    for
      embed <- lin(s"${P}embed_tokens")
      norm <- w(s"${P}norm.weight")
      head <- if cat.ty("language_model.lm_head.weight").isEmpty then pure(embed) else lin("language_model.lm_head")
      blocks <- (0 until cfg.layers).foldLeft(pure(Vector.empty[Block35]): Vector[Block35] ! R)((acc, i) =>
        acc.flatMap(v => block(i).map(v :+ _)))
    yield new Qwen35(cfg, embed, norm, head, blocks, embed.scales.dtype)

/** A MODEL FAMILY: reads its config.json, knows its stop tokens, and loads its program over a catalog of weights */
trait LmFamily:
  def eos: Set[Int]
  def load[R[_]](cat: Catalog)(using In[Tensor, R], In[Throws % ShapeError, R]): Lm ! R

object LmFamily:
  /** the families this program runs, by `model_type` */
  val supported: Set[String] = DecoderConfig.families + "qwen3_5"
  def parse(configText: String): LmFamily =
    val t = Json.fromText(configText)("model_type").string
    if t == "qwen3_5" then
      val c = Qwen35Config.parse(configText)
      require(c.experts == 0, "Qwen3.5/3.6 with a mixture of experts is not implemented in Weft yet")
      new LmFamily:
        def eos = c.eos
        def load[R[_]](cat: Catalog)(using In[Tensor, R], In[Throws % ShapeError, R]): Lm ! R = Qwen35.load[R](c, cat)
    else
      val c = DecoderConfig.parse(configText)
      new LmFamily:
        def eos = c.eos
        def load[R[_]](cat: Catalog)(using In[Tensor, R], In[Throws % ShapeError, R]): Lm ! R = Decoder.load[R](c, cat)
