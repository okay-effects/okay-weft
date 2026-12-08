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
final case class QLinear(w: T, scales: T, biases: T, bias: Option[T] = None)

final case class Layer(inNorm: T, postNorm: T, q: QLinear, k: QLinear, v: QLinear, o: QLinear,
    qNorm: Option[T], kNorm: Option[T],
    gate: QLinear, up: QLinear, down: QLinear)

/** the KV cache as a VALUE of the program: a buffer of keys and one of values a layer, `len` positions written. A
 * step returns the next cache; the old one is still a value (a fork is keeping it). */
final case class KvState(k: Vector[T], v: Vector[T], len: Int, cap: Int)

/** A DECODER AS A PROGRAM over the Tensor effect: quantized blocks (GQA attention, RoPE, a SwiGLU MLP; q/k RMS norms
 * when the files have them: Qwen3; projection biases when they have them: Qwen2), the output layer tied or its own.
 * Nothing here names a backend, a device or a file: weights are asked by
 * name and type, the rest is the tensors' operations. */
final class Decoder private (val config: DecoderConfig, val embed: QLinear, val norm: T, val head: QLinear,
    val layers: Vector[Layer], val dtype: DType):
  import config.*

  private def seq[A, R[_]](xs: Vector[A ! R]): Vector[A] ! R =
    xs.foldLeft(pure(Vector.empty[A]): Vector[A] ! R)((acc, x) => acc.flatMap(v => x.map(v :+ _)))

  /** an empty cache with room for `cap` positions */
  def newCache[R[_]](cap: Int = 256)(using In[Tensor, R], In[Throws % ShapeError, R]): KvState ! R =
    val ty = Ty(dtype, Shape(1, kvHeads, cap, headDim))
    for
      ks <- seq[T, R](Vector.fill(config.layers)(Tensor.zeros[R](ty)))
      vs <- seq[T, R](Vector.fill(config.layers)(Tensor.zeros[R](ty)))
      _ <- Tensor.sweep[R]((ks ++ vs)*)
    yield KvState(ks, vs, 0, cap)

  /** room for `need` positions: the buffers grown (256 at a time) with what they hold copied over */
  private def ensure[R[_]](st: KvState, need: Int)(using In[Tensor, R], In[Throws % ShapeError, R]): KvState ! R =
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
        _ <- Tensor.sweep[R]((ks ++ vs)*)
      yield KvState(ks, vs, st.len, cap)

  private def lin[R[_]](l: QLinear, x: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    Tensor.qmatmul[R](x, l.w, l.scales, l.biases, group, bits).flatMap(y =>
      l.bias.fold(pure(y): T ! R)(b => Tensor.add[R](y, b)))

  /** one decoder block on `x` [1, n, hidden]: the new hidden states and the layer's updated key and value buffers */
  private def block[R[_]](l: Layer, x: T, kBuf: T, vBuf: T, offset: Int, n: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, T, T) ! R =
    val scale = (1.0 / math.sqrt(headDim)).toFloat
    def heads4(t: T, count: Int, norm: Option[T]): T ! R =
      for
        r <- Tensor.reshape[R](t, Shape(1, n, count, headDim))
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
      q <- Tensor.rope[R](q0, offset, ropeTheta)
      k <- Tensor.rope[R](k0, offset, ropeTheta)
      kb <- Tensor.sliceUpdate[R](kBuf, k, List(0, 0, offset, 0))
      vb <- Tensor.sliceUpdate[R](vBuf, v1, List(0, 0, offset, 0))
      keys <- Tensor.slice[R](kb, List(0, 0, 0, 0), List(1, kvHeads, offset + n, headDim))
      values <- Tensor.slice[R](vb, List(0, 0, 0, 0), List(1, kvHeads, offset + n, headDim))
      a <- Tensor.attention[R](q, keys, values, scale, causal = n > 1)
      at <- Tensor.transpose[R](a, 0, 2, 1, 3)
      af <- Tensor.reshape[R](at, Shape(1, n, heads * headDim))
      o <- lin[R](l.o, af)
      h <- Tensor.add[R](x, o)
      m <- Tensor.rmsNorm[R](h, l.postNorm, eps)
      g <- lin[R](l.gate, m)
      u <- lin[R](l.up, m)
      gs <- Tensor.silu[R](g)
      gu <- Tensor.mul[R](gs, u)
      d <- lin[R](l.down, gu)
      out <- Tensor.add[R](h, d)
    yield (out, kb, vb)

  /** THE STEP: the tokens `ids` [1, n] fed after `st.len` positions; the logits of the last position [1, 1, vocab]
   * and the cache moved on by n. Each layer ends with a sweep: only its output and the caches are kept. */
  def step[R[_]](ids: T, st0: KvState)(using In[Tensor, R], In[Throws % ShapeError, R]): (T, KvState) ! R =
    val n = ids.shape.dims(1).value.get.toInt
    val offset = st0.len
    def layerLoop(i: Int, h: T, st: KvState): (T, KvState) ! R =
      if i == config.layers then pure((h, st))
      else
        block[R](layers(i), h, st.k(i), st.v(i), offset, n).flatMap { (out, kb, vb) =>
          val next = st.copy(k = st.k.updated(i, kb), v = st.v.updated(i, vb))
          Tensor.sweep[R]((out +: (next.k ++ next.v))*).flatMap(_ => layerLoop(i + 1, out, next)) }
    for
      st <- ensure[R](st0, offset + n)
      e <- Tensor.embed[R](ids, embed.w, embed.scales, embed.biases, group, bits)
      _ <- Tensor.sweep[R]((e +: (st.k ++ st.v))*)
      r <- layerLoop(0, e, st)
      (h, st1) = r
      last <- if n == 1 then pure(h) else Tensor.slice[R](h, List(0, n - 1, 0), List(1, n, hidden))
      hn <- Tensor.rmsNorm[R](last, norm, eps)
      logits <- lin[R](head, hn)
      _ <- Tensor.sweep[R]((logits +: (st1.k ++ st1.v))*)
    yield (logits, st1.copy(len = offset + n))

  /** GREEDY GENERATION: the prompt in one step, then one token a step until `max` tokens or a stop token. Every
   * token is sent (`Emit`) as it is chosen. The next token is chosen ON THE DEVICE (argmax) and only it is read. */
  def generate[R[_]](prompt: Vector[Int], max: Int, stop: Set[Int], sampling: Sampling = Sampling.greedy)(
      using In[Tensor, R], In[Throws % ShapeError, R], In[Emit % Int, R]): Vector[Int] ! R =
    continue[R](prompt, None, max, stop, sampling).map(_._1)

  /** the same from a cache that already holds some positions (`from`: the positions kept, `from.len` of them), the
   * `rest` of the prompt fed after them: what a turn that begins with the last turn's text does not compute again.
   * The cache after it is returned (its `len` the tokens fed); it holds values of the backend that ran it and lives
   * until a sweep does not keep it. */
  def continue[R[_]](rest: Vector[Int], from: Option[KvState], max: Int, stop: Set[Int],
      sampling: Sampling = Sampling.greedy)(
      using In[Tensor, R], In[Throws % ShapeError, R], In[Emit % Int, R]): (Vector[Int], KvState) ! R =
    require(rest.nonEmpty, "at least one token is fed to get the next one")
    def emit(t: Int): Unit ! R = Emit.send[Int, R](t)
    def chosen(logits: T, st: KvState, i: Int): Int ! R =
      for
        a <- if sampling.temperature <= 0 then Tensor.argmax[R](logits)
          else Tensor.sample[R](logits, sampling.temperature, sampling.topK, sampling.topP, sampling.seed + i)
        _ <- Tensor.sweep[R]((a +: (st.k ++ st.v))*)
        t <- Tensor.readInts[R](a)
      yield t.head
    // a stop token ends the text: it is neither sent nor kept
    def loop(count: Int, token: Int, st: KvState, acc: Vector[Int]): (Vector[Int], KvState) ! R =
      if stop.contains(token) then pure((acc, st))
      else
        emit(token).flatMap { _ =>
          val kept = acc :+ token
          if count >= max then pure((kept, st))
          else
            for
              ids <- Tensor.ids[R](Shape(1, 1), token)
              r <- step[R](ids, st)
              t <- chosen(r._1, r._2, count)
              out <- loop(count + 1, t, r._2, kept)
            yield out }
    for
      cache <- from.fold(newCache[R]((rest.length + max + 255) / 256 * 256))(pure(_))
      ids <- Tensor.ids[R](Shape(1, rest.length), rest*)
      r <- step[R](ids, cache)
      first <- chosen(r._1, r._2, 0)
      out <- loop(1, first, r._2, Vector.empty)
    yield out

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
