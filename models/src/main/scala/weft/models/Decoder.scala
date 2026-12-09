package weft.models

import okay.effects.json.Json
import okay.scala3.*
import okay.scala3.std.*
import weft.*

/** A decoder-only transformer's shape, from its config.json: the Qwen3, Qwen2, Llama and Mistral families */
final case class DecoderConfig(
    hidden: Int, intermediate: Int, layers: Int, heads: Int, kvHeads: Int, headDim: Int, vocab: Int, ropeTheta: Float,
    eps: Float, group: Int, bits: Int, eos: Set[Int], tiedHead: Boolean)

object DecoderConfig:
  val families = Set("qwen3", "qwen2", "llama", "mistral")
  def parse(text: String): DecoderConfig =
    val j = Json.fromText(text)
    require(families(j("model_type").string), s"a model of ${families.mkString(", ")} expected, not ${j("model_type")}")
    val q = j.field("quantization").getOrElse(
      sys.error("an unquantized model: this program reads MLX-quantized weights (quantization in config.json)"))
    val eos = j.field("eos_token_id").map(e => scala.util.Try(Set(e.int)).getOrElse(e.list.map(_.int).toSet))
    val heads = j("num_attention_heads").int
    DecoderConfig(j("hidden_size").int, j("intermediate_size").int, j("num_hidden_layers").int,
      heads, j("num_key_value_heads").int, j.field("head_dim").map(_.int).getOrElse(j("hidden_size").int / heads),
      j("vocab_size").int,
      j("rope_theta").double.toFloat, j("rms_norm_eps").double.toFloat, q("group_size").int, q("bits").int,
      eos.getOrElse(Set.empty), j.field("tie_word_embeddings").forall(_.boolean))

/** HOW A TOKEN IS CHOSEN: greedily (temperature 0), or drawn from softmax(logits / temperature) among the `topK`
 * likeliest (0: all) and of them the smallest set reaching `topP` (1: all). `seed` makes the run reproducible: step i
 * draws with seed + i */
final case class Sampling(temperature: Float = 0f, topK: Int = 0, topP: Float = 1f, seed: Int = 0)

object Sampling:
  val greedy: Sampling = Sampling()

/** a quantized linear layer: packed weights, a scale and a bias per group; a Qwen2 projection has a bias too */
final case class QLinear(w: T, scales: T, biases: T, bias: Option[T] = None, group: Int = 0, bits: Int = 0)

final case class Layer(inNorm: T, postNorm: T, q: QLinear, k: QLinear, v: QLinear, o: QLinear,
    qNorm: Option[T], kNorm: Option[T],
    gate: QLinear, up: QLinear, down: QLinear)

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
      l.bias.fold(pure(y): T ! R)(b => Tensor.add[R](y, b)))

  /** THE PER-SEQUENCE WORK of a block (SPEC §16): the projected rows `qx`, `kx`, `vx` [1, n, ...] of ONE sequence
   * (n tokens after `offset` positions): heads, RoPE at its offset, its buffers written, attention over its own cache.
   * The attention output [1, n, heads*headDim] and the layer's updated key and value buffers */
  private def attend[R[_]](l: Layer, qx: T, kx: T, vx: T, kBuf: T, vBuf: T, offset: Int, n: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, T, T) ! R =
    val scale = (1.0 / math.sqrt(headDim)).toFloat
    def heads4(t: T, count: Int, norm: Option[T]): T ! R =
      for
        r <- Tensor.reshape[R](t, Shape(1, n, count, headDim))
        m <- norm.fold(pure(r): T ! R)(w => Tensor.rmsNorm[R](r, w, eps))
        tr <- Tensor.transpose[R](m, 0, 2, 1, 3)
      yield tr
    for
      q0 <- heads4(qx, heads, l.qNorm)
      k0 <- heads4(kx, kvHeads, l.kNorm)
      v1 <- heads4(vx, kvHeads, None)
      q <- Tensor.rope[R](q0, offset, ropeTheta)
      k <- Tensor.rope[R](k0, offset, ropeTheta)
      kb <- Tensor.sliceUpdate[R](kBuf, k, List(0, 0, offset, 0))
      vb <- Tensor.sliceUpdate[R](vBuf, v1, List(0, 0, offset, 0))
      keys <- Tensor.slice[R](kb, List(0, 0, 0, 0), List(1, kvHeads, offset + n, headDim))
      values <- Tensor.slice[R](vb, List(0, 0, 0, 0), List(1, kvHeads, offset + n, headDim))
      a <- Tensor.attention[R](q, keys, values, scale, causal = n > 1)
      at <- Tensor.transpose[R](a, 0, 2, 1, 3)
      af <- Tensor.reshape[R](at, Shape(1, n, heads * headDim))
    yield (af, kb, vb)

  /** THE ROWS AFTER ATTENTION: the output projection, the residual, the MLP, the residual. `x` and `af` [1, rows, ..] */
  private def after[R[_]](l: Layer, x: T, af: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    for
      o <- lin[R](l.o, af)
      h <- Tensor.add[R](x, o)
      m <- Tensor.rmsNorm[R](h, l.postNorm, eps)
      g <- lin[R](l.gate, m)
      u <- lin[R](l.up, m)
      gs <- Tensor.silu[R](g)
      gu <- Tensor.mul[R](gs, u)
      d <- lin[R](l.down, gu)
      out <- Tensor.add[R](h, d)
    yield out

  /** one decoder block on `x` [1, n, hidden]: the new hidden states and the layer's updated key and value buffers */
  private def block[R[_]](l: Layer, x: T, kBuf: T, vBuf: T, offset: Int, n: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, T, T) ! R =
    for
      xn <- Tensor.rmsNorm[R](x, l.inNorm, eps)
      qx <- lin[R](l.q, xn)
      kx <- lin[R](l.k, xn)
      vx <- lin[R](l.v, xn)
      a <- attend[R](l, qx, kx, vx, kBuf, vBuf, offset, n)
      out <- after[R](l, x, a._1)
    yield (out, a._2, a._3)

  /** THE STEP: the tokens `ids` [1, n] fed after `st.len` positions; the logits of the last position [1, 1, vocab]
   * and the cache moved on by n. Each layer ends with a sweep: only its output and the caches are kept. */
  def step[R[_]](ids: T, stIn: KvState, extra: List[T] = Nil)(using In[Tensor, R], In[Throws % ShapeError, R])
      : (T, KvState) ! R =
    val n = ids.shape.dims(1).value.get.toInt
    val offset = stIn.len
    def layerLoop(i: Int, h: T, st: KvState): (T, KvState) ! R =
      if i == config.layers then pure((h, st))
      else
        block[R](layers(i), h, st.k(i), st.v(i), offset, n).flatMap { (out, kb, vb) =>
          val next = st.copy(k = st.k.updated(i, kb), v = st.v.updated(i, vb))
          Tensor.sweep[R]((out +: (next.k ++ next.v ++ extra))*).flatMap(_ => layerLoop(i + 1, out, next)) }
    for
      st0 <- own[R](stIn)
      st <- ensure[R](st0, offset + n, ids :: extra)
      e <- Tensor.embed[R](ids, embed.w, embed.scales, embed.biases, group, bits)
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
    if count == 1 then
      Tensor.ids[R](Shape(1, 1), tokens.head).flatMap(ids => step[R](ids, sts0.head).map((l, s) => (l, Vector(s))))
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

object Decoder:
  /** the model's weights asked of the effect, by name, each declared with the type the files hold (checked there) */
  def load[R[_]](cfg: DecoderConfig, cat: Catalog)(using In[Tensor, R], In[Throws % ShapeError, R]): Decoder ! R =
    def w(name: String): T ! R =
      cat.ty(name) match
        case Some(ty) => Tensor.weight[R](name, ty)
        case None => Throws.raise[ShapeError, R](ShapeError(s"the model's files have no tensor $name"))
    def opt(name: String): Option[T] ! R =
      if cat.ty(name).isEmpty then pure(None: Option[T]) else w(name).map(Some(_))
    def lin(prefix: String): QLinear ! R =
      for
        a <- w(s"$prefix.weight")
        b <- w(s"$prefix.scales")
        c <- w(s"$prefix.biases")
        bias <- opt(s"$prefix.bias")
      yield QLinear(a, b, c, bias)
    def layer(i: Int): Layer ! R =
      val p = s"model.layers.$i"
      for
        inN <- w(s"$p.input_layernorm.weight")
        postN <- w(s"$p.post_attention_layernorm.weight")
        q <- lin(s"$p.self_attn.q_proj")
        k <- lin(s"$p.self_attn.k_proj")
        v <- lin(s"$p.self_attn.v_proj")
        o <- lin(s"$p.self_attn.o_proj")
        qn <- opt(s"$p.self_attn.q_norm.weight")
        kn <- opt(s"$p.self_attn.k_norm.weight")
        g <- lin(s"$p.mlp.gate_proj")
        u <- lin(s"$p.mlp.up_proj")
        d <- lin(s"$p.mlp.down_proj")
      yield Layer(inN, postN, q, k, v, o, qn, kn, g, u, d)
    for
      embed <- lin("model.embed_tokens")
      norm <- w("model.norm.weight")
      head <- if cfg.tiedHead then pure(embed) else lin("lm_head")
      layers <- (0 until cfg.layers).foldLeft(pure(Vector.empty[Layer]): Vector[Layer] ! R)((acc, i) =>
        acc.flatMap(v => layer(i).map(v :+ _)))
    yield new Decoder(cfg, embed, norm, head, layers, embed.scales.dtype)
