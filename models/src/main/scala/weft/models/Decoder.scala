package weft.models

import okay.effects.json.Json
import okay.scala3.*
import okay.scala3.std.*
import weft.*

/** A decoder-only transformer's shape, from its config.json: the Qwen3, Qwen2, Llama and Mistral families */
final case class DecoderConfig(
    hidden: Int, intermediate: Int, layers: Int, heads: Int, kvHeads: Int, headDim: Int, vocab: Int, ropeTheta: Float,
    eps: Float, group: Int, bits: Int, eos: Set[Int], tiedHead: Boolean, layerMap: Vector[Int] = Vector.empty,
    rope: RopeSpec = RopeSpec.plain, fused: Boolean = false, kinds: Vector[LayerKind] = Vector.empty,
    attnScale: Float = 0f, gelu: Boolean = false, embedScale: Float = 1f, centred: Boolean = false,
    moe: Option[MoeSpec] = None, qkFull: Boolean = false, layerScale: Map[Int, Float] = Map.empty,
    writes: Vector[ResidualWrite] = Vector.empty):
  /** how layer i (an application) turns positions and which keys it sees */
  def kind(i: Int): LayerKind = if kinds.isEmpty then LayerKind(0, ropeTheta, rope) else kinds(i)
  def scale: Float = if attnScale > 0f then attnScale else (1.0 / math.sqrt(headDim)).toFloat

/** A MIXTURE OF EXPERTS (OLMoE, Qwen3-MoE, Mixtral): `experts` of which each token takes `perToken`, their scores
 * normalised when `normTopK`; the router and experts under `key` in a layer (`mlp`, `block_sparse_moe`); the layers
 * in `dense` have an ordinary MLP (Qwen3-MoE's `mlp_only_layers` and sparse step) */
final case class MoeSpec(experts: Int, perToken: Int, normTopK: Boolean, key: String, dense: Int => Boolean)

/** what differs between layers: the sliding window (0: all the past), the rope's base and spec (Gemma 3: local layers
 * 10000 and a window, every sixth layer global with the long base) */
final case class LayerKind(window: Int, base: Float, rope: RopeSpec)

/** HOW POSITIONS TURN THE HEADS: the angle step of each pair (`freqs`, empty: base^(-2j/dims)), the rotation's factor,
 * and the dimensions rotated (0: all). Read from `rope_scaling`: `llama3` (Llama 3.x: low frequencies divided by
 * `factor`, a smooth band between), `longrope`/`su` (Phi-3: per-pair factors, as mlx_lm applies them — the long set
 * at every length — and the attention factor), `linear`; anything else is REFUSED, not guessed (a wrong rope gives
 * fluent text that is wrong only far into a long context) */
final case class RopeSpec(freqs: Vector[Float], mscale: Float, dims: Int, scale: Float = 1f)

object RopeSpec:
  val plain: RopeSpec = RopeSpec(Vector.empty, 1f, 0)

  def parse(j: Json, headDim: Int, base: Double): RopeSpec =
    val rotary = j.field("partial_rotary_factor").map(_.double).filter(_ < 1.0).map(f => (headDim * f).toInt).getOrElse(0)
    val rd = if rotary == 0 then headDim else rotary
    def steps(i: Int): Double = math.pow(base, -2.0 * i / rd)
    val plainFreqs = Vector.tabulate(rd / 2)(i => steps(i).toFloat)
    j.field("rope_scaling").filter(_ != Json.Null) match
      case None => RopeSpec(Vector.empty, 1f, rotary)
      case Some(s) =>
        val kind = s.field("rope_type").orElse(s.field("type")).map(_.string).getOrElse("default")
        kind match
          case "default" => RopeSpec(Vector.empty, 1f, rotary)
          case "linear" => RopeSpec(Vector.empty, 1f, rotary, (1.0 / s("factor").double).toFloat)
          case "llama3" =>
            val factor = s("factor").double
            val low = s.field("low_freq_factor").map(_.double).getOrElse(1.0)
            val high = s.field("high_freq_factor").map(_.double).getOrElse(4.0)
            val old = s.field("original_max_position_embeddings").map(_.double).getOrElse(8192.0)
            val freqs = Vector.tabulate(rd / 2) { i =>
              val inv = steps(i)
              val wavelen = 2 * math.Pi / inv
              if wavelen > old / low then inv / factor
              else if wavelen < old / high then inv
              else
                val smooth = (old / wavelen - low) / (high - low)
                (1 - smooth) * inv / factor + smooth * inv
            }.map(_.toFloat)
            RopeSpec(freqs, 1f, rotary)
          case "longrope" | "su" =>
            val long = s("long_factor").list.map(_.double)
            require(long.length == rd / 2, s"long_factor has ${long.length} numbers, ${rd / 2} wanted")
            val max = j("max_position_embeddings").double
            val orig = j.field("original_max_position_embeddings").map(_.double).getOrElse(4096.0)
            val factor = max / orig
            val m = if factor <= 1.0 then 1.0 else math.sqrt(1 + math.log(factor) / math.log(orig))
            RopeSpec(long.zipWithIndex.map((f, i) => (1.0 / (f * math.pow(base, 2.0 * i / rd))).toFloat), m.toFloat, rotary)
          case other => sys.error(s"rope_scaling of type $other is not in the library (llama3, longrope, linear): refused " +
            "rather than run with the wrong positions")

object DecoderConfig:
  val families = Set("qwen3", "qwen2", "llama", "mistral", "phi3", "gemma3_text", "olmoe", "qwen3_moe", "mixtral")
  def parse(text: String): DecoderConfig =
    val j = Json.fromText(text)
    require(families(j("model_type").string), s"a model of ${families.mkString(", ")} expected, not ${j("model_type")}")
    val q = j.field("quantization").getOrElse(
      sys.error("an unquantized model: this program reads MLX-quantized weights (quantization in config.json)"))
    val eos = j.field("eos_token_id").map(e => scala.util.Try(Set(e.int)).getOrElse(e.list.map(_.int).toSet))
    val heads = j("num_attention_heads").int
    // A LOOPED OR CUT MODEL (`okay_layer_map`, as mlx-scala's): application i runs the weights of layer map(i) of the
    // files — a layer's weights serve several applications, each with its own cache; `layers` counts applications
    val map = j.field("okay_layer_map").map(_.list.map(_.int)).getOrElse(Vector.empty)
    val kind = j("model_type").string
    val gemma = kind == "gemma3_text"
    val moe = kind match
      case "olmoe" => Some(MoeSpec(j("num_experts").int, j("num_experts_per_tok").int,
        j.field("norm_topk_prob").exists(_.boolean), "mlp", _ => false))
      case "qwen3_moe" =>
        val step = j.field("decoder_sparse_step").map(_.int).getOrElse(1)
        val only = j.field("mlp_only_layers").map(_.list.map(_.int).toSet).getOrElse(Set.empty[Int])
        Some(MoeSpec(j("num_experts").int, j("num_experts_per_tok").int, j.field("norm_topk_prob").forall(_.boolean),
          "mlp", i => only(i) || j("num_experts").int == 0 || (i + 1) % step != 0))
      case "mixtral" => Some(MoeSpec(j("num_local_experts").int, j("num_experts_per_tok").int, true,
        "block_sparse_moe", _ => false))
      case _ => None
    val count = if map.nonEmpty then map.size else j("num_hidden_layers").int
    val headDim = j.field("head_dim").map(_.int).getOrElse(j("hidden_size").int / heads)
    val base = j("rope_theta").double
    val rope = RopeSpec.parse(j, headDim, base)
    val kinds = if !gemma then Vector.empty else
      val pattern = j("sliding_window_pattern").int
      val window = j("sliding_window").int
      val local = j.field("rope_local_base_freq").map(_.double.toFloat).getOrElse(10000f)
      Vector.tabulate(count)(i => if (i + 1) % pattern == 0 then LayerKind(0, base.toFloat, rope)
        else LayerKind(window, local, RopeSpec.plain))
    DecoderConfig(j("hidden_size").int, j("intermediate_size").int,
      if map.nonEmpty then map.size else j("num_hidden_layers").int,
      heads, j("num_key_value_heads").int, j.field("head_dim").map(_.int).getOrElse(j("hidden_size").int / heads),
      j("vocab_size").int,
      j("rope_theta").double.toFloat, j("rms_norm_eps").double.toFloat, q("group_size").int, q("bits").int,
      eos.getOrElse(Set.empty), j.field("tie_word_embeddings").forall(_.boolean), map, rope, kind == "phi3", kinds,
      if gemma then (1.0 / math.sqrt(j("query_pre_attn_scalar").double)).toFloat else 0f, gemma,
      if gemma then math.sqrt(j("hidden_size").double).toFloat else 1f, gemma, moe, kind == "olmoe",
      // a patch's `layer_scale` (okay_patch): application i's contribution to the residual stream, times a number
      j.field("okay_patch").flatMap(_.field("layer_scale")).map(_.record.map((k, v) => k.toInt -> v.double.toFloat).toMap)
        .getOrElse(Map.empty),
      j.field("okay_patch").fold(Vector.empty)(ResidualWrite.parse))

/** HOW A TOKEN IS CHOSEN: greedily (temperature 0), or drawn from softmax(logits / temperature) among the `topK`
 * likeliest (0: all) and of them the smallest set reaching `topP` (1: all). `seed` makes the run reproducible: step i
 * draws with seed + i. OpenAI's penalties: a token already generated loses `presencePenalty` once and
 * `frequencyPenalty` per occurrence (`Lm.penalized`). */
final case class Sampling(temperature: Float = 0f, topK: Int = 0, topP: Float = 1f, seed: Int = 0,
    presencePenalty: Float = 0f, frequencyPenalty: Float = 0f)

object Sampling:
  val greedy: Sampling = Sampling()

/** a quantized linear layer: packed weights, a scale and a bias per group; a Qwen2 projection has a bias too */
final case class QLinear(w: T, scales: T, biases: T, bias: Option[T] = None, group: Int = 0, bits: Int = 0,
    lora: Option[LoraW] = None)

final case class Layer(inNorm: T, postNorm: T, q: QLinear, k: QLinear, v: QLinear, o: QLinear,
    qNorm: Option[T], kNorm: Option[T],
    mlp: Mlp, preFf: Option[T] = None, postFf: Option[T] = None, resScale: Float = 1f,
    writes: Vector[ResidualWrite] = Vector.empty)

/** a layer's feed-forward: a gated MLP, or experts (their weights stacked [E, N, K'], a router choosing `perToken`) */
sealed trait Mlp
object Mlp:
  final case class Dense(gate: QLinear, up: QLinear, down: QLinear) extends Mlp
  final case class Sparse(router: QLinear, gate: QLinear, up: QLinear, down: QLinear) extends Mlp

/** the KV cache as a VALUE of the program: a buffer of keys and one of values a layer, `len` positions written. A
 * step returns the next cache; the old one is still a value (a fork is keeping it). */
final case class KvState(k: Vector[T], v: Vector[T], len: Int, cap: Int, stack: Option[KvStack] = None)

/** the buffers of several sequences STACKED (SPEC §16.3): a layer's keys `ks(i)` and values `vs(i)` are [rows, Hkv, cap, D]; a
 * state with a stack holds its rows there (`row`) and no buffers of its own (`k` and `v` are empty). `id` names the
 * stack: states that share it were made by one step */
final case class KvStack(ks: Vector[T], vs: Vector[T], row: Int, rows: Int, id: Long)

object KvStack:
  private val ids = java.util.concurrent.atomic.AtomicLong(0)
  def fresh(): Long = ids.incrementAndGet()

/** A DECODER AS A PROGRAM over the Tensor effect: quantized blocks (GQA attention, RoPE, a SwiGLU MLP; q/k RMS norms
 * when the files have them: Qwen3; projection biases when they have them: Qwen2), the output layer tied or its own.
 * Nothing here names a backend, a device or a file: weights are asked by
 * name and type, the rest is the tensors' operations. */
final class Decoder private (val config: DecoderConfig, val embed: QLinear, val norm: T, val head: QLinear,
    val layers: Vector[Layer], val dtype: DType) extends Lm:
  import config.*
  type State = KvState
  def fresh[R[_]](capacity: Int, extra: List[T] = Nil)(using In[Tensor, R], In[Throws % ShapeError, R]): KvState ! R =
    newCache[R](capacity, extra)
  def keep(st: KvState): List[T] = st.stack.fold((st.k ++ st.v).toList)(s => (s.ks ++ s.vs).toList)
  def length(st: KvState): Int = st.len
  def cut(st: KvState, len: Int): Option[KvState] = if len <= st.len then Some(st.copy(len = len)) else None

  private def seq[A, R[_]](xs: Vector[A ! R]): Vector[A] ! R =
    xs.foldLeft(pure(Vector.empty[A]): Vector[A] ! R)((acc, x) => acc.flatMap(v => x.map(v :+ _)))

  /** an empty cache with room for `cap` positions */
  def newCache[R[_]](cap: Int = 256, extra: List[T] = Nil)(using In[Tensor, R], In[Throws % ShapeError, R]): KvState ! R =
    val ty = Ty(dtype, Shape(1, kvHeads, cap, headDim))
    for
      ks <- seq[T, R](Vector.fill(config.layers)(Tensor.zeros[R](ty)))
      vs <- seq[T, R](Vector.fill(config.layers)(Tensor.zeros[R](ty)))
      _ <- Tensor.sweep[R]((ks ++ vs ++ extra)*)
    yield KvState(ks, vs, 0, cap)

  /** a state with buffers of its own: a stacked one takes its rows out of the stack (views of it) */
  private def own[R[_]](st: KvState)(using In[Tensor, R], In[Throws % ShapeError, R]): KvState ! R =
    st.stack match
      case None => pure(st)
      case Some(s) =>
        def rows(bufs: Vector[T]): Vector[T] ! R =
          seq[T, R](bufs.map(b => Tensor.slice[R](b, List(s.row, 0, 0, 0), List(s.row + 1, kvHeads, st.cap, headDim))))
        for k <- rows(s.ks); v <- rows(s.vs) yield KvState(k, v, st.len, st.cap)

  /** room for `need` positions: the buffers grown (256 at a time) with what they hold copied over. `extra`: tensors of
   * other states the program still needs (a sweep here must not free them) */
  private def ensure[R[_]](st: KvState, need: Int, extra: List[T] = Nil)(
      using In[Tensor, R], In[Throws % ShapeError, R]): KvState ! R =
    if need <= st.cap then pure(st)
    else
      val cap = (need + 255) / 256 * 256
      val ty = Ty(dtype, Shape(1, kvHeads, cap, headDim))
      def bigger(old: T): T ! R =
        for
          z <- Tensor.zeros[R](ty)
          kept <- Tensor.slice[R](old, List(0, 0, 0, 0), List(1, kvHeads, st.len, headDim))
          grown <- if st.len == 0 then pure(z) else Tensor.sliceUpdate[R](z, kept, List(0, 0, 0, 0))
        yield grown
      for
        ks <- seq[T, R](st.k.map(bigger))
        vs <- seq[T, R](st.v.map(bigger))
        _ <- Tensor.sweep[R]((ks ++ vs ++ extra)*)
      yield KvState(ks, vs, st.len, cap)

  private def lin[R[_]](l: QLinear, x: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    Tensor.qmatmul[R](x, l.w, l.scales, l.biases, group, bits).flatMap(y =>
      l.bias.fold(pure(y): T ! R)(b => Tensor.add[R](y, b))).flatMap(y => Adapter[R](l, x, y))

  /** THE PER-SEQUENCE WORK of a block (SPEC §16): the projected rows `qx`, `kx`, `vx` [1, n, ...] of ONE sequence
   * (n tokens after `offset` positions): heads, RoPE at its offset, its buffers written, attention over its own cache.
   * The attention output [1, n, heads*headDim] and the layer's updated key and value buffers */
  private def attend[R[_]](l: Layer, kind: LayerKind, qx: T, kx: T, vx: T, kBuf: T, vBuf: T, offset: Int, n: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, T, T) ! R =
    val scale = config.scale
    val rp = kind.rope
    // a SLIDING WINDOW: the query at position p sees the keys p - window + 1 .. p. One token: the keys cut to the window;
    // a prompt (n > 1) past the window: a mask of what each query sees
    val windowed = kind.window > 0 && offset + n > kind.window
    val from = if windowed && n == 1 then offset + 1 - kind.window else 0
    def windowMask: Vector[Float] =
      val total = offset + n
      Vector.tabulate(n * total) { i =>
        val (row, key) = (i / total, i % total)
        val pos = offset + row
        if key <= pos && pos - key < kind.window then 1f else 0f }
    def heads4(t: T, count: Int, norm: Option[T]): T ! R =
      for
        // OLMoE norms the whole projection [1, n, count*headDim], the others each head
        t1 <- if qkFull then norm.fold(pure(t): T ! R)(w => Tensor.rmsNorm[R](t, w, eps)) else pure(t)
        r <- Tensor.reshape[R](t1, Shape(1, n, count, headDim))
        m <- if qkFull then pure(r) else norm.fold(pure(r): T ! R)(w => Tensor.rmsNorm[R](r, w, eps))
        tr <- Tensor.transpose[R](m, 0, 2, 1, 3)
      yield tr
    for
      q0 <- heads4(qx, heads, l.qNorm)
      k0 <- heads4(kx, kvHeads, l.kNorm)
      v1 <- heads4(vx, kvHeads, None)
      q <- Tensor.rope[R](q0, offset, kind.base, rp.dims, rp.scale, rp.freqs, rp.mscale)
      k <- Tensor.rope[R](k0, offset, kind.base, rp.dims, rp.scale, rp.freqs, rp.mscale)
      kb <- Tensor.sliceUpdate[R](kBuf, k, List(0, 0, offset, 0))
      vb <- Tensor.sliceUpdate[R](vBuf, v1, List(0, 0, offset, 0))
      keys <- Tensor.slice[R](kb, List(0, 0, from, 0), List(1, kvHeads, offset + n, headDim))
      values <- Tensor.slice[R](vb, List(0, 0, from, 0), List(1, kvHeads, offset + n, headDim))
      a <- (if windowed && n > 1 then
        Tensor.const[R](Shape(1, 1, n, offset + n), windowMask*).flatMap(m =>
          Tensor.attentionMask[R](q, keys, values, scale, m))
      else Tensor.attention[R](q, keys, values, scale, causal = n > 1))
      at <- Tensor.transpose[R](a, 0, 2, 1, 3)
      af <- Tensor.reshape[R](at, Shape(1, n, heads * headDim))
    yield (af, kb, vb)

  /** the feed-forward on the normed rows [1, n, hidden] */
  private def feedForward[R[_]](mlp: Mlp, x: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    def act(g: T): T ! R = if gelu then Tensor.gelu[R](g) else Tensor.silu[R](g)
    mlp match
      case Mlp.Dense(gate, up, down) =>
        for g <- lin[R](gate, x); u <- lin[R](up, x); gs <- act(g); gu <- Tensor.mul[R](gs, u); d <- lin[R](down, gu) yield d
      case Mlp.Sparse(router, gate, up, down) =>
        val spec = config.moe.get
        val k = spec.perToken
        val n = x.shape.dims(1).value.get.toInt
        def experts(w: QLinear, in: T, idx: T): T ! R =
          Tensor.gatherQMatMul[R](in, w.w, w.scales, w.biases, idx, if w.group == 0 then group else w.group,
            if w.bits == 0 then bits else w.bits).flatMap(y => Adapter.experts[R](w, in, idx, y))
        for
          logits <- lin[R](router, x)
          gates <- Tensor.softmax[R](logits)
          inds <- Tensor.topK[R](gates, k)
          s0 <- Tensor.takeAlong[R](gates, inds)
          scores <- if spec.normTopK then Tensor.sum[R](s0, 2, keep = true).flatMap(t => Tensor.div[R](s0, t)) else pure(s0)
          xe <- Tensor.reshape[R](x, Shape(1, n, 1, 1, hidden))
          g <- experts(gate, xe, inds)
          u <- experts(up, xe, inds)
          gs <- act(g)
          gu <- Tensor.mul[R](gs, u)
          y <- experts(down, gu, inds)
          y4 <- Tensor.reshape[R](y, Shape(1, n, k, hidden))
          sc <- Tensor.cast[R](scores, y.ty.dtype)
          sc4 <- Tensor.reshape[R](sc, Shape(1, n, k, 1))
          weighted <- Tensor.mul[R](y4, sc4)
          mixed <- Tensor.sum[R](weighted, 2)
        yield mixed

  /** THE ROWS AFTER ATTENTION: the output projection, the residual, the MLP, the residual. `x` and `af` [1, rows, ..] */
  private def after[R[_]](l: Layer, x: T, af: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    // Gemma: the attention's output normed BEFORE the residual (postNorm), the MLP between its own two norms
    val sandwich = l.preFf.isDefined
    for
      o <- lin[R](l.o, af)
      on0 <- if sandwich then Tensor.rmsNorm[R](o, l.postNorm, eps) else pure(o)
      on <- if l.resScale == 1f then pure(on0) else Tensor.scale[R](on0, l.resScale)
      h <- Tensor.add[R](x, on)
      m <- Tensor.rmsNorm[R](h, l.preFf.getOrElse(l.postNorm), eps)
      d <- feedForward[R](l.mlp, m)
      dn0 <- l.postFf.fold(pure(d): T ! R)(w => Tensor.rmsNorm[R](d, w, eps))
      dn <- if l.resScale == 1f then pure(dn0) else Tensor.scale[R](dn0, l.resScale)
      sum <- Tensor.add[R](h, dn)
      out <- ResidualWrite[R](sum, l.writes, eps)
    yield out

  /** one decoder block on `x` [1, n, hidden]: the new hidden states and the layer's updated key and value buffers */
  private def block[R[_]](l: Layer, kind: LayerKind, x: T, kBuf: T, vBuf: T, offset: Int, n: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, T, T) ! R =
    for
      xn <- Tensor.rmsNorm[R](x, l.inNorm, eps)
      qx <- lin[R](l.q, xn)
      kx <- lin[R](l.k, xn)
      vx <- lin[R](l.v, xn)
      a <- attend[R](l, kind, qx, kx, vx, kBuf, vBuf, offset, n)
      out <- after[R](l, x, a._1)
    yield (out, a._2, a._3)

  /** one block over B sequences' rows `x` [1, B, hidden] (one token each; SPEC §16): the weights read once for all
   * rows, the attention of each sequence on its own row and its own buffers. The new rows and each sequence's buffers */
  private def blockMany[R[_]](l: Layer, kind: LayerKind, x: T, kBufs: Vector[T], vBufs: Vector[T], offsets: Vector[Int])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Vector[T], Vector[T]) ! R =
    val rows = offsets.length
    def row(t: T, i: Int, width: Int): T ! R = Tensor.slice[R](t, List(0, i, 0), List(1, i + 1, width))
    def each(i: Int, qx: T, kx: T, vx: T, acc: Vector[(T, T, T)]): Vector[(T, T, T)] ! R =
      if i == rows then pure(acc)
      else
        for
          q <- row(qx, i, heads * headDim)
          k <- row(kx, i, kvHeads * headDim)
          v <- row(vx, i, kvHeads * headDim)
          r <- attend[R](l, kind, q, k, v, kBufs(i), vBufs(i), offsets(i), 1)
          out <- each(i + 1, qx, kx, vx, acc :+ r)
        yield out
    for
      xn <- Tensor.rmsNorm[R](x, l.inNorm, eps)
      qx <- lin[R](l.q, xn)
      kx <- lin[R](l.k, xn)
      vx <- lin[R](l.v, xn)
      rs <- each(0, qx, kx, vx, Vector.empty)
      af <- if rows == 1 then pure(rs.head._1) else Tensor.concat[R](rs.map(_._1).toList, 1)
      out <- after[R](l, x, af)
    yield (out, rs.map(_._2), rs.map(_._3))

  /** THE STEP: the tokens `ids` [1, n] fed after `st.len` positions; the logits of the last position [1, 1, vocab]
   * and the cache moved on by n. Each layer ends with a sweep: only its output and the caches are kept. */
  def step[R[_]](ids: T, stIn: KvState, extra: List[T] = Nil)(using In[Tensor, R], In[Throws % ShapeError, R])
      : (T, KvState) ! R =
    val n = ids.shape.dims(1).value.get.toInt
    val offset = stIn.len
    def layerLoop(i: Int, h: T, st: KvState): (T, KvState) ! R =
      if i == config.layers then pure((h, st))
      else
        block[R](layers(i), config.kind(i), h, st.k(i), st.v(i), offset, n).flatMap { (out, kb, vb) =>
          val next = st.copy(k = st.k.updated(i, kb), v = st.v.updated(i, vb))
          Tensor.sweep[R]((out +: (next.k ++ next.v ++ extra))*).flatMap(_ => layerLoop(i + 1, out, next)) }
    for
      st0 <- own[R](stIn)
      st <- ensure[R](st0, offset + n, ids :: extra)
      e0 <- Tensor.embed[R](ids, embed.w, embed.scales, embed.biases, group, bits)
      e <- if embedScale != 1f then Tensor.scale[R](e0, embedScale) else pure(e0)
      _ <- Tensor.sweep[R]((e +: (st.k ++ st.v ++ extra))*)
      r <- layerLoop(0, e, st)
      (h, st1) = r
      last <- if n == 1 then pure(h) else Tensor.slice[R](h, List(0, n - 1, 0), List(1, n, hidden))
      hn <- Tensor.rmsNorm[R](last, norm, eps)
      logits <- lin[R](head, hn)
      _ <- Tensor.sweep[R]((logits +: (st1.k ++ st1.v ++ extra))*)
    yield (logits, st1.copy(len = offset + n))

  /** one block over B sequences whose buffers are STACKED (SPEC §16.2): `kStack`, `vStack` [B, Hkv, cap, D], row b the
   * buffers of sequence b, which has `offsets(b)` positions. Everything is one operation over the B rows: the head
   * layout, RoPE at each row's own position, the write of the new key and value, the attention over each row's own
   * length: a handful of kernels a layer, whatever B is. The new rows and the stacked buffers */
  private def blockStacked[R[_]](l: Layer, x: T, kStack: T, vStack: T, offsets: List[Int])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, T, T) ! R =
    val b = offsets.length
    val scale = (1.0 / math.sqrt(headDim)).toFloat
    // [1, B, count * D] -> [B, count, 1, D]: the batch first, the one position last
    def heads4(t: T, count: Int, norm: Option[T]): T ! R =
      for
        r <- Tensor.reshape[R](t, Shape(b, 1, count, headDim))
        m <- norm.fold(pure(r): T ! R)(w => Tensor.rmsNorm[R](r, w, eps))
        tr <- Tensor.transpose[R](m, 0, 2, 1, 3)
      yield tr
    for
      xn <- Tensor.rmsNorm[R](x, l.inNorm, eps)
      qx <- lin[R](l.q, xn)
      kx <- lin[R](l.k, xn)
      vx <- lin[R](l.v, xn)
      q0 <- heads4(qx, heads, l.qNorm)
      k0 <- heads4(kx, kvHeads, l.kNorm)
      v1 <- heads4(vx, kvHeads, None)
      q <- Tensor.ropeRows[R](q0, offsets, ropeTheta)
      k <- Tensor.ropeRows[R](k0, offsets, ropeTheta)
      kb <- Tensor.writeRows[R](kStack, k, offsets)
      vb <- Tensor.writeRows[R](vStack, v1, offsets)
      // the attention reads no further than the longest row (a view: the buffers' padding is not read)
      keys <- Tensor.slice[R](kb, List(0, 0, 0, 0), List(b, kvHeads, offsets.max + 1, headDim))
      values <- Tensor.slice[R](vb, List(0, 0, 0, 0), List(b, kvHeads, offsets.max + 1, headDim))
      a <- Tensor.attendRows[R](q, keys, values, scale, offsets.map(_ + 1))
      at <- Tensor.transpose[R](a, 0, 2, 1, 3)
      af <- Tensor.reshape[R](at, Shape(1, b, heads * headDim))
      out <- after[R](l, x, af)
    yield (out, kb, vb)

  /** B SEQUENCES, ONE TOKEN EACH (SPEC §16): the rows go through every weight together. With several sequences their
   * buffers are STACKED (SPEC §16.2, §16.3): the states a step returns are rows of one stack that stays as it is while
   * the same sequences go on (no copy, the writes in place); a sequence that joins or leaves, or a buffer that must
   * grow, rebuilds the stack once. The states of a step are CONSUMED by the next: their stack is written into. */
  def stepMany[R[_]](tokens: Vector[Int], sts0: Vector[KvState])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Vector[KvState]) ! R =
    require(tokens.nonEmpty && tokens.length == sts0.length, "one token for each state")
    val count = tokens.length
    val stackable = config.kinds.isEmpty && embedScale == 1f && config.rope == RopeSpec.plain
    if count == 1 then
      Tensor.ids[R](Shape(1, 1), tokens.head).flatMap(ids => step[R](ids, sts0.head).map((l, s) => (l, Vector(s))))
    else if !stackable then stepRows[R](tokens, sts0)
    else
      val offsets = sts0.map(_.len).toList
      val first = sts0.head.stack
      val shared = first.isDefined && sts0.indices.forall(i => sts0(i).stack.exists(s =>
        s.id == first.get.id && s.row == i && s.rows == count)) && sts0.forall(s => s.len + 1 <= s.cap)
      def held(sts: Vector[KvState]): List[T] = sts.toList.flatMap(keep)
      /** the stacked buffers of every layer: the stack the states share, or one made of their own buffers */
      def current: (Vector[T], Vector[T]) ! R =
        if shared then pure((first.get.ks, first.get.vs))
        else
          val target = sts0.map(s => math.max(s.cap, (s.len + 1 + 255) / 256 * 256)).max
          def room(i: Int, sts: Vector[KvState]): Vector[KvState] ! R =
            if i == count then pure(sts)
            else
              ensure[R](sts(i), math.max(sts(i).len + 1, target), held(sts.patch(i, Nil, 1)))
                .flatMap(s => room(i + 1, sts.updated(i, s)))
          for
            owned <- sts0.foldLeft(pure(Vector.empty[KvState]): Vector[KvState] ! R)((acc, s) =>
              acc.flatMap(v => own[R](s).map(v :+ _)))
            grown <- room(0, owned)
            ks <- seq[T, R]((0 until config.layers).toVector.map(i => Tensor.concat[R](grown.map(_.k(i)).toList, 0)))
            vs <- seq[T, R]((0 until config.layers).toVector.map(i => Tensor.concat[R](grown.map(_.v(i)).toList, 0)))
            _ <- Tensor.sweep[R]((ks ++ vs)*)
          yield (ks, vs)
      def layerLoop(i: Int, h: T, ks: Vector[T], vs: Vector[T]): (T, Vector[T], Vector[T]) ! R =
        if i == config.layers then pure((h, ks, vs))
        else
          blockStacked[R](layers(i), h, ks(i), vs(i), offsets).flatMap { (out, kb, vb) =>
            val (ks1, vs1) = (ks.updated(i, kb), vs.updated(i, vb))
            Tensor.sweep[R]((out :: (ks1 ++ vs1).toList)*).flatMap(_ => layerLoop(i + 1, out, ks1, vs1)) }
      for
        stacks <- current
        (ks0, vs0) = stacks
        ids <- Tensor.ids[R](Shape(1, count), tokens*)
        e <- Tensor.embed[R](ids, embed.w, embed.scales, embed.biases, group, bits)
        _ <- Tensor.sweep[R]((e :: (ks0 ++ vs0).toList)*)
        r <- layerLoop(0, e, ks0, vs0)
        (h, ks1, vs1) = r
        hn <- Tensor.rmsNorm[R](h, norm, eps)
        logits <- lin[R](head, hn)
        _ <- Tensor.sweep[R]((logits :: (ks1 ++ vs1).toList)*)
        cap = ks1.head.shape.dims(2).value.get.toInt
        id = KvStack.fresh()
      yield (logits, sts0.indices.toVector.map(s =>
        KvState(Vector.empty, Vector.empty, sts0(s).len + 1, cap, Some(KvStack(ks1, vs1, s, count, id)))))

  /** every state its own attention (any layer kinds, scaled embeddings): the weights are still read once */
  private def stepRows[R[_]](tokens: Vector[Int], sts0: Vector[KvState])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Vector[KvState]) ! R =
    val count = tokens.length
    def held(sts: Vector[KvState]): List[T] = sts.toList.flatMap(keep)
    // room for one more position in each state; a sweep while growing one keeps the others
    def room(i: Int, sts: Vector[KvState]): Vector[KvState] ! R =
      if i == count then pure(sts)
      else ensure[R](sts(i), sts(i).len + 1, held(sts.patch(i, Nil, 1))).flatMap(s => room(i + 1, sts.updated(i, s)))
    def layerLoop(i: Int, h: T, sts: Vector[KvState]): (T, Vector[KvState]) ! R =
      if i == config.layers then pure((h, sts))
      else
        blockMany[R](layers(i), config.kind(i), h, sts.map(_.k(i)), sts.map(_.v(i)), sts.map(_.len)).flatMap { (out, kbs, vbs) =>
          val next = sts.indices.toVector.map(s => sts(s).copy(k = sts(s).k.updated(i, kbs(s)), v = sts(s).v.updated(i, vbs(s))))
          Tensor.sweep[R]((out :: held(next))*).flatMap(_ => layerLoop(i + 1, out, next)) }
    for
      sts <- room(0, sts0)
      ids <- Tensor.ids[R](Shape(1, count), tokens*)
      e0 <- Tensor.embed[R](ids, embed.w, embed.scales, embed.biases, group, bits)
      e <- if embedScale != 1f then Tensor.scale[R](e0, embedScale) else pure(e0)
      _ <- Tensor.sweep[R]((e :: held(sts))*)
      r <- layerLoop(0, e, sts)
      (h, sts1) = r
      hn <- Tensor.rmsNorm[R](h, norm, eps)
      logits <- lin[R](head, hn)
      _ <- Tensor.sweep[R]((logits :: held(sts1))*)
    yield (logits, sts1.map(s => s.copy(len = s.len + 1)))



object Decoder:
  /** the model's weights asked of the effect, by name, each declared with the type the files hold (checked there) */
  def load[R[_]](cfg: DecoderConfig, cat: Catalog)(using In[Tensor, R], In[Throws % ShapeError, R]): Decoder ! R =
    def w(name: String): T ! R =
      cat.ty(name) match
        case Some(ty) => Tensor.weight[R](name, ty)
        case None => Throws.raise[ShapeError, R](ShapeError(s"the model's files have no tensor $name"))
    def opt(name: String): Option[T] ! R =
      if cat.ty(name).isEmpty then pure(None: Option[T]) else w(name).map(Some(_))
    // Gemma's norms are 1 + w (in float32)
    def norm(name: String): T ! R =
      if !cfg.centred then w(name) else cat.ty(name) match
        case Some(ty) => Tensor.centred[R](name, ty)
        case None => Throws.raise[ShapeError, R](ShapeError(s"the model's files have no tensor $name"))
    def lin(prefix: String): QLinear ! R = linBase(prefix).flatMap(l => Adapter.attach[R](cat, prefix, l))
    def linBase(prefix: String): QLinear ! R =
      for
        a <- w(s"$prefix.weight")
        b <- w(s"$prefix.scales")
        c <- w(s"$prefix.biases")
        bias <- opt(s"$prefix.bias")
      yield QLinear(a, b, c, bias)
    // a fused projection's part: rows `from` until `to` of the weights, scales and biases (the groups run along the input)
    def part(name: String, from: Int, to: Int): QLinear ! R =
      def rows(suffix: String): T ! R = cat.ty(s"$name.$suffix") match
        case Some(ty) => Tensor.weightRows[R](s"$name.$suffix", ty, from, to)
        case None => Throws.raise[ShapeError, R](ShapeError(s"the model's files have no tensor $name.$suffix"))
      for a <- rows("weight"); b <- rows("scales"); c <- rows("biases") yield QLinear(a, b, c)
    // experts: stacked in the files (`switch_mlp`, as mlx_lm writes them) or kept apart (`experts.N.<name>`)
    def stacked(whole: String, apart: Int => String, spec: MoeSpec): QLinear ! R =
      def part(suffix: String, ty: Ty): T ! R =
        Tensor.weightStack[R]((0 until spec.experts).toVector.map(e => s"${apart(e)}.$suffix"), ty)
      if cat.ty(s"$whole.weight").isDefined then lin(whole)
      else
        def one(suffix: String): Ty ! R = cat.ty(s"${apart(0)}.$suffix") match
          case Some(ty) => pure(ty)
          case None => Throws.raise[ShapeError, R](ShapeError(s"the model's files have neither $whole nor ${apart(0)}"))
        for
          tw <- one("weight"); ts <- one("scales"); tb <- one("biases")
          a <- part("weight", tw); b <- part("scales", ts); c <- part("biases", tb)
          l <- Adapter.attach[R](cat, whole, QLinear(a, b, c))
        yield l
    def mlpOf(i: Int, p: String): Mlp ! R = cfg.moe match
      case Some(spec) if !spec.dense(i) =>
        val key = s"$p.${spec.key}"
        // Mixtral names the experts' parts w1 (gate), w3 (up), w2 (down)
        val (g, u, d) = if spec.key == "block_sparse_moe" then ("w1", "w3", "w2") else ("gate_proj", "up_proj", "down_proj")
        for
          r <- lin(s"$key.gate")
          gate <- stacked(s"$key.switch_mlp.gate_proj", e => s"$key.experts.$e.$g", spec)
          up <- stacked(s"$key.switch_mlp.up_proj", e => s"$key.experts.$e.$u", spec)
          down <- stacked(s"$key.switch_mlp.down_proj", e => s"$key.experts.$e.$d", spec)
        yield Mlp.Sparse(r, gate, up, down)
      case _ =>
        for g <- lin(s"$p.mlp.gate_proj"); u <- lin(s"$p.mlp.up_proj"); d <- lin(s"$p.mlp.down_proj") yield Mlp.Dense(g, u, d)
    def fusedLayer(i: Int): Layer ! R =
      val p = s"model.layers.$i"
      val q = cfg.heads * cfg.headDim
      val kv = cfg.kvHeads * cfg.headDim
      for
        inN <- w(s"$p.input_layernorm.weight")
        postN <- w(s"$p.post_attention_layernorm.weight")
        qp <- part(s"$p.self_attn.qkv_proj", 0, q).flatMap(l => Adapter.attach[R](cat, s"$p.self_attn.q_proj", l))
        kp <- part(s"$p.self_attn.qkv_proj", q, q + kv).flatMap(l => Adapter.attach[R](cat, s"$p.self_attn.k_proj", l))
        vp <- part(s"$p.self_attn.qkv_proj", q + kv, q + 2 * kv).flatMap(l => Adapter.attach[R](cat, s"$p.self_attn.v_proj", l))
        o <- lin(s"$p.self_attn.o_proj")
        g <- part(s"$p.mlp.gate_up_proj", 0, cfg.intermediate).flatMap(l => Adapter.attach[R](cat, s"$p.mlp.gate_proj", l))
        u <- part(s"$p.mlp.gate_up_proj", cfg.intermediate, 2 * cfg.intermediate).flatMap(l => Adapter.attach[R](cat, s"$p.mlp.up_proj", l))
        d <- lin(s"$p.mlp.down_proj")
      yield Layer(inN, postN, qp, kp, vp, o, None, None, Mlp.Dense(g, u, d))
    def layer(i: Int): Layer ! R =
      if cfg.fused then fusedLayer(i) else plainLayer(i)
    def plainLayer(i: Int): Layer ! R =
      val p = s"model.layers.$i"
      for
        inN <- norm(s"$p.input_layernorm.weight")
        postN <- norm(s"$p.post_attention_layernorm.weight")
        q <- lin(s"$p.self_attn.q_proj")
        k <- lin(s"$p.self_attn.k_proj")
        v <- lin(s"$p.self_attn.v_proj")
        o <- lin(s"$p.self_attn.o_proj")
        qn <- if cfg.centred then norm(s"$p.self_attn.q_norm.weight").map(Some(_)) else opt(s"$p.self_attn.q_norm.weight")
        kn <- if cfg.centred then norm(s"$p.self_attn.k_norm.weight").map(Some(_)) else opt(s"$p.self_attn.k_norm.weight")
        mlp <- mlpOf(i, p)
        pre <- if cfg.centred then norm(s"$p.pre_feedforward_layernorm.weight").map(Some(_)) else pure(None: Option[T])
        post <- if cfg.centred then norm(s"$p.post_feedforward_layernorm.weight").map(Some(_)) else pure(None: Option[T])
      yield Layer(inN, postN, q, k, v, o, qn, kn, mlp, pre, post)
    for
      embed <- lin("model.embed_tokens")
      finalNorm <- norm("model.norm.weight")
      // the output layer: its own when the files have one, else the embeddings (tied)
      head <- if cat.ty("lm_head.weight").isDefined then lin("lm_head") else pure(embed)
      // each distinct layer of the files read once; an application is the layer its map names (itself without a map)
      applications = if cfg.layerMap.isEmpty then (0 until cfg.layers).toVector else cfg.layerMap
      read <- applications.distinct.foldLeft(pure(Map.empty[Int, Layer]): Map[Int, Layer] ! R)((acc, i) =>
        acc.flatMap(m => layer(i).map(l => m + (i -> l))))
      // an application's own layer: the files' layer with the patch's scale of the application's contribution
      // an application's writes into the residual, too
      layers = applications.zipWithIndex.map { (i, app) =>
        val l = cfg.layerScale.get(app).fold(read(i))(f => read(i).copy(resScale = f))
        l.copy(writes = cfg.writes.filter(_.layer == app))
      }
    yield new Decoder(cfg, embed, finalNorm, head, layers, embed.scales.dtype)
