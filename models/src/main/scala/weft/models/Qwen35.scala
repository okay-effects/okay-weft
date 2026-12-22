package weft.models

import okay.effects.json.Json
import okay.scala3.*
import okay.scala3.std.*
import weft.*

/** Qwen3.5's shape (config.json's text_config): which layers are linear, the sizes of the linear attention */
final case class Qwen35Config(
    hidden: Int, layers: Int, heads: Int, kvHeads: Int, headDim: Int, ropeDims: Int, ropeTheta: Float, eps: Float,
    interval: Int, linearKeyHeads: Int, linearValueHeads: Int, linearKeyDim: Int, linearValueDim: Int,
    convKernel: Int, group: Int, bits: Int, eos: Set[Int], tiedHead: Boolean, experts: Int, expertsPerToken: Int, normTopK: Boolean,
    quantized: Map[String, (Int, Int)]):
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
      t.field("num_experts").map(_.int).getOrElse(0), t.field("num_experts_per_tok").map(_.int).getOrElse(0),
      t.field("norm_topk_prob").forall(_.boolean),
      q.record.collect { case (k, o: Json.Obj) => k -> (o("group_size").int, o("bits").int) }.toMap)

/** a layer's state: a full-attention layer's key and value buffers, or a linear layer's convolution window and delta
 * state (a few kilobytes a token cheaper: it does not grow with the text) */
enum LayerState:
  case Kv(k: T, v: T)
  /** conv [1, kernel-1, convDim] (the activations' type), delta [1, Hv, Dv, Dk] (float32) */
  case Lin(conv: T, delta: T)

/** the state of Qwen3.5 as a value: `len` positions fed, `cap` positions of room in the key buffers */
final case class HybridState(layers: Vector[LayerState], len: Int, cap: Int, stack: Option[HStack] = None)

/** the states of several sequences STACKED (SPEC §16.3, §16.4): layer i is a `Kv` of [B, Hkv, cap, D] buffers or a `Lin`
 * of a [B, kernel-1, convDim] window and a [B, Hv, Dv, Dk] delta state; a state with a stack is row `row` of it and has no
 * layers of its own. `id` names the stack: states that share it were made by one step */
final case class HStack(layers: Vector[LayerState], row: Int, rows: Int, id: Long)

object HStack:
  private val ids = java.util.concurrent.atomic.AtomicLong(0)
  def fresh(): Long = ids.incrementAndGet()

/** A linear layer's weights: the projections, the convolution, the decay parameters, the norm of the output */
final case class LinearW(qkv: QLinear, z: QLinear, a: QLinear, b: QLinear, out: QLinear, conv: T, aLog: T, dtBias: T,
    norm: T)
final case class FullW(q: QLinear, k: QLinear, v: QLinear, o: QLinear, qNorm: T, kNorm: T)
final case class Dense35(gate: QLinear, up: QLinear, down: QLinear)
/** a mixture of experts: the router, the experts (their weights stacked [E, N, K']), a shared expert and its gate */
final case class Moe35(router: QLinear, gate: QLinear, up: QLinear, down: QLinear, sGate: QLinear, sUp: QLinear,
    sDown: QLinear, sRouter: QLinear)
final case class Block35(inNorm: T, postNorm: T, mixer: Either[LinearW, FullW], mlp: Either[Dense35, Moe35])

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

  private def stackTensors(l: LayerState): List[T] = l match
    case LayerState.Kv(k, v) => List(k, v)
    case LayerState.Lin(c, d) => List(c, d)
  private def tensors(st: HybridState): List[T] =
    st.stack.fold(st.layers.toList)(_.layers.toList).flatMap(stackTensors)
  def keep(st: HybridState): List[T] = tensors(st)
  def length(st: HybridState): Int = st.len
  /** a recurrent state cannot go back: only to where it is */
  def cut(st: HybridState, len: Int): Option[HybridState] = if len == st.len then Some(st) else None

  private def kvTy(cap: Int) = Ty(dtype, Shape(1, kvHeads, cap, headDim))
  def fresh[R[_]](capacity: Int, extra: List[T] = Nil)(using In[Tensor, R], In[Throws % ShapeError, R]): HybridState ! R =
    val cap = (capacity + 255) / 256 * 256
    seq[LayerState, R]((0 until layers).toVector.map { i =>
      if isLinear(i) then
        for c <- Tensor.zeros[R](Ty(dtype, Shape(1, convKernel - 1, convDim)))
            d <- Tensor.zeros[R](Ty(DType.F32, Shape(1, linearValueHeads, linearValueDim, linearKeyDim)))
        yield LayerState.Lin(c, d)
      else for k <- Tensor.zeros[R](kvTy(cap)); v <- Tensor.zeros[R](kvTy(cap)) yield LayerState.Kv(k, v) })
      .flatMap(ls => Tensor.sweep[R]((tensors(HybridState(ls, 0, cap)) ++ extra)*).map(_ => HybridState(ls, 0, cap)))

  /** room for `need` positions in the key buffers: grown (256 at a time) with what they hold copied over. `extra`:
   * tensors of other states the program still needs (a sweep here must not free them) */
  private def ensure[R[_]](st: HybridState, need: Int, extra: List[T] = Nil)(
      using In[Tensor, R], In[Throws % ShapeError, R]): HybridState ! R =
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
        Tensor.sweep[R]((tensors(next) ++ extra)*).map(_ => next) }

  private def lin[R[_]](l: QLinear, x: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    Tensor.qmatmul[R](x, l.w, l.scales, l.biases, if l.group == 0 then group else l.group, if l.bits == 0 then bits else l.bits)
      .flatMap(y =>
      l.bias.fold(pure(y): T ! R)(b => Tensor.add[R](y, b))).flatMap(y => Adapter[R](l, x, y))

  private def part[R[_]](x: T, n: Int, from: Int, to: Int, h: Int, d: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    for s <- Tensor.slice[R](x, List(0, 0, from), List(1, n, to)); r <- Tensor.reshape[R](s, Shape(1, n, h, d)) yield r

  /** a LINEAR layer over the rows of one or several sequences (SPEC §16): `xn` [1, rows, hidden], the rows of
   * sequence i being `ns(i)` consecutive ones. The projections run on all rows (the weights read once); the
   * convolution and the delta rule on each sequence's own rows and its own state. The output [1, rows, hidden] and the
   * states after */
  private def linearMany[R[_]](w: LinearW, xn: T, sts: Vector[LayerState.Lin], ns: Vector[Int])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Vector[LayerState.Lin]) ! R =
    val inv = (1.0 / math.sqrt(linearKeyDim)).toFloat
    val starts = ns.scanLeft(0)(_ + _)
    def rowsOf(t: T, i: Int, width: Int): T ! R =
      if ns.length == 1 then pure(t) else Tensor.slice[R](t, List(0, starts(i), 0), List(1, starts(i + 1), width))
    def core(n: Int, st: LayerState.Lin, qkv: T, z0: T, beta: T, g: T): (T, LayerState.Lin) ! R =
      for
        z <- Tensor.reshape[R](z0, Shape(1, n, linearValueHeads, linearValueDim))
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
      yield (flat, LayerState.Lin(conv, state))
    for
      qkv <- lin[R](w.qkv, xn)
      z0 <- lin[R](w.z, xn)
      b0 <- lin[R](w.b, xn)
      beta <- Tensor.sigmoid[R](b0)
      a0 <- lin[R](w.a, xn)
      g <- Tensor.decayGate[R](w.aLog, a0, w.dtBias)
      rs <- seq[(T, LayerState.Lin), R](sts.indices.toVector.map { i =>
        for
          qkvI <- rowsOf(qkv, i, convDim); zI <- rowsOf(z0, i, valueDim)
          bI <- rowsOf(beta, i, linearValueHeads); gI <- rowsOf(g, i, linearValueHeads)
          r <- core(ns(i), sts(i), qkvI, zI, bI, gI)
        yield r })
      flat <- if rs.length == 1 then pure(rs.head._1) else Tensor.concat[R](rs.map(_._1).toList, 1)
      out <- lin[R](w.out, flat)
    yield (out, rs.map(_._2))

  /** a FULL-attention layer over the rows of one or several sequences, as `linearMany`: the projections on all rows
   * (an output gate, partial RoPE), the attention of each sequence at its own offset over its own buffers */
  private def fullMany[R[_]](w: FullW, xn: T, kvs: Vector[LayerState.Kv], offsets: Vector[Int], ns: Vector[Int])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Vector[LayerState.Kv]) ! R =
    val scale = (1.0 / math.sqrt(headDim)).toFloat
    val starts = ns.scanLeft(0)(_ + _)
    def rowsOf(t: T, i: Int, width: Int): T ! R =
      if ns.length == 1 then pure(t) else Tensor.slice[R](t, List(0, starts(i), 0), List(1, starts(i + 1), width))
    def core(n: Int, offset: Int, kBuf: T, vBuf: T, qx: T, kx: T, vx: T): (T, LayerState.Kv) ! R =
      for
        qg <- Tensor.reshape[R](qx, Shape(1, n, heads, 2 * headDim))
        q1 <- Tensor.slice[R](qg, List(0, 0, 0, 0), List(1, n, heads, headDim))
        gs <- Tensor.slice[R](qg, List(0, 0, 0, headDim), List(1, n, heads, 2 * headDim))
        gate <- Tensor.reshape[R](gs, Shape(1, n, heads * headDim))
        qnrm <- Tensor.rmsNorm[R](q1, w.qNorm, eps)
        qt <- Tensor.transpose[R](qnrm, 0, 2, 1, 3)
        q <- Tensor.rope[R](qt, offset, ropeTheta, ropeDims)
        kr <- Tensor.reshape[R](kx, Shape(1, n, kvHeads, headDim))
        kn <- Tensor.rmsNorm[R](kr, w.kNorm, eps)
        kt <- Tensor.transpose[R](kn, 0, 2, 1, 3)
        k <- Tensor.rope[R](kt, offset, ropeTheta, ropeDims)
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
      yield (gated, LayerState.Kv(kb, vb))
    for
      qx <- lin[R](w.q, xn)
      kx <- lin[R](w.k, xn)
      vx <- lin[R](w.v, xn)
      rs <- seq[(T, LayerState.Kv), R](kvs.indices.toVector.map { i =>
        for
          q <- rowsOf(qx, i, heads * 2 * headDim); k <- rowsOf(kx, i, kvHeads * headDim)
          v <- rowsOf(vx, i, kvHeads * headDim)
          r <- core(ns(i), offsets(i), kvs(i).k, kvs(i).v, q, k, v)
        yield r })
      flat <- if rs.length == 1 then pure(rs.head._1) else Tensor.concat[R](rs.map(_._1).toList, 1)
      o <- lin[R](w.o, flat)
    yield (o, rs.map(_._2))

  /** the MLP of a layer on the normed input [1, n, hidden] */
  private def mlp[R[_]](m: Either[Dense35, Moe35], x: T, n: Int)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    def swiglu(g: QLinear, u: QLinear, d: QLinear, in: T): T ! R =
      for gg <- lin[R](g, in); uu <- lin[R](u, in); gs <- Tensor.silu[R](gg); gu <- Tensor.mul[R](gs, uu); o <- lin[R](d, gu)
      yield o
    m match
      case Left(d) => swiglu(d.gate, d.up, d.down, x)
      case Right(e) =>
        val k = expertsPerToken
        def experts(w: QLinear, in: T, idx: T): T ! R =
          Tensor.gatherQMatMul[R](in, w.w, w.scales, w.biases, idx, if w.group == 0 then group else w.group,
            if w.bits == 0 then bits else w.bits).flatMap(y => Adapter.experts[R](w, in, idx, y))
        for
          logits <- lin[R](e.router, x)
          gates <- Tensor.softmax[R](logits)
          inds <- Tensor.topK[R](gates, k)
          s0 <- Tensor.takeAlong[R](gates, inds)
          scores <- if normTopK then Tensor.sum[R](s0, 2, keep = true).flatMap(t => Tensor.div[R](s0, t)) else pure(s0)
          xe <- Tensor.reshape[R](x, Shape(1, n, 1, 1, hidden))
          g <- experts(e.gate, xe, inds)
          u <- experts(e.up, xe, inds)
          gs <- Tensor.silu[R](g)
          gu <- Tensor.mul[R](gs, u)
          y <- experts(e.down, gu, inds)
          y4 <- Tensor.reshape[R](y, Shape(1, n, k, hidden))
          sc <- Tensor.cast[R](scores, y.ty.dtype)
          sc4 <- Tensor.reshape[R](sc, Shape(1, n, k, 1))
          weighted <- Tensor.mul[R](y4, sc4)
          mixed <- Tensor.sum[R](weighted, 2)
          shared <- swiglu(e.sGate, e.sUp, e.sDown, x)
          sg0 <- lin[R](e.sRouter, x)
          sg <- Tensor.sigmoid[R](sg0)
          gated <- Tensor.mul[R](sg, shared)
          out <- Tensor.add[R](mixed, gated)
        yield out

  /** a block over the rows of one or several sequences: layer `i`'s state of each sequence, its offset and its rows */
  private def blockMany[R[_]](b: Block35, x: T, lss: Vector[LayerState], offsets: Vector[Int], ns: Vector[Int])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Vector[LayerState]) ! R =
    val wrong = Throws.raise[ShapeError, R](ShapeError("a layer's state is not of its kind"))
    for
      xn <- Tensor.rmsNorm[R](x, b.inNorm, eps)
      mixed <- b.mixer match
        case Left(w) =>
          val lins = lss.collect { case l: LayerState.Lin => l }
          if lins.length != lss.length then wrong
          else linearMany[R](w, xn, lins, ns).map((o, s) => (o, s: Vector[LayerState]))
        case Right(w) =>
          val kvs = lss.collect { case l: LayerState.Kv => l }
          if kvs.length != lss.length then wrong
          else fullMany[R](w, xn, kvs, offsets, ns).map((o, s) => (o, s: Vector[LayerState]))
      h <- Tensor.add[R](x, mixed._1)
      m <- Tensor.rmsNorm[R](h, b.postNorm, eps)
      d <- mlp[R](b.mlp, m, ns.sum)
      out <- Tensor.add[R](h, d)
    yield (out, mixed._2)

  private def held(sts: Vector[HybridState]): List[T] = sts.toList.flatMap(tensors)

  /** all layers over the embedded rows `e` [1, rows, hidden] of sequences in states `sts` (room already made), the
   * sequence i taking `ns(i)` rows: the hidden rows after the last layer and the states after (their `len` not moved) */
  private def forward[R[_]](e: T, sts0: Vector[HybridState], ns: Vector[Int], extra: List[T] = Nil)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Vector[HybridState]) ! R =
    val offsets = sts0.map(_.len)
    def layerLoop(i: Int, h: T, sts: Vector[HybridState]): (T, Vector[HybridState]) ! R =
      if i == layers then pure((h, sts))
      else
        blockMany[R](blocks(i), h, sts.map(_.layers(i)), offsets, ns).flatMap { (out, lss) =>
          val next = sts.indices.toVector.map(s => sts(s).copy(layers = sts(s).layers.updated(i, lss(s))))
          Tensor.sweep[R]((out :: held(next) ++ extra)*).flatMap(_ => layerLoop(i + 1, out, next)) }
    layerLoop(0, e, sts0)

  /** a LINEAR layer over B sequences of one token with STACKED states (SPEC §16.4): `st.conv` [B, kernel-1, convDim] and
   * `st.delta` [B, Hv, Dv, Dk]. The projections on the B rows; the convolution, the delta rule (one kernel over the
   * batch) on the stacks. The output [1, B, hidden] and the stacks after */
  private def linearStacked[R[_]](w: LinearW, xn: T, st: LayerState.Lin, b: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, LayerState.Lin) ! R =
    val inv = (1.0 / math.sqrt(linearKeyDim)).toFloat
    def part4(x: T, from: Int, to: Int, h: Int, d: Int): T ! R =
      for s <- Tensor.slice[R](x, List(0, 0, from), List(b, 1, to)); r <- Tensor.reshape[R](s, Shape(b, 1, h, d)) yield r
    for
      qkv0 <- lin[R](w.qkv, xn)
      qkv <- Tensor.reshape[R](qkv0, Shape(b, 1, convDim))
      z0 <- lin[R](w.z, xn)
      z <- Tensor.reshape[R](z0, Shape(b, 1, linearValueHeads, linearValueDim))
      b0 <- lin[R](w.b, xn)
      beta1 <- Tensor.sigmoid[R](b0)
      beta <- Tensor.reshape[R](beta1, Shape(b, 1, linearValueHeads))
      a0 <- lin[R](w.a, xn)
      g1 <- Tensor.decayGate[R](w.aLog, a0, w.dtBias)
      g <- Tensor.reshape[R](g1, Shape(b, 1, linearValueHeads))
      input <- Tensor.concat[R](List(st.conv, qkv), 1)
      conv <- Tensor.slice[R](input, List(0, 1, 0), List(b, convKernel, convDim))
      c0 <- Tensor.conv1d[R](input, w.conv)
      cv <- Tensor.silu[R](c0)
      q0 <- part4(cv, 0, keyDim, linearKeyHeads, linearKeyDim)
      k0 <- part4(cv, keyDim, 2 * keyDim, linearKeyHeads, linearKeyDim)
      v <- part4(cv, 2 * keyDim, convDim, linearValueHeads, linearValueDim)
      qn <- Tensor.normalize[R](q0, 1e-6f * inv * inv)
      q <- Tensor.scale[R](qn, inv * inv)
      kn <- Tensor.normalize[R](k0, 1e-6f * inv * inv)
      k <- Tensor.scale[R](kn, inv)
      r <- Tensor.deltaRule[R](q, k, v, g, beta, st.delta)
      (y, state) = r
      yn <- Tensor.rmsNorm[R](y, w.norm, eps)
      gated <- Tensor.siluGate[R](y, z, yn)
      flat <- Tensor.reshape[R](gated, Shape(1, b, valueDim))
      out <- lin[R](w.out, flat)
    yield (out, LayerState.Lin(conv, state))

  /** a FULL-attention layer over B sequences of one token with STACKED buffers `kv.k`, `kv.v` [B, Hkv, cap, D]: the
   * projections on the B rows, RoPE at each row's position, the write in place, the attention over each row's length */
  private def fullStacked[R[_]](w: FullW, xn: T, kv: LayerState.Kv, offsets: List[Int])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, LayerState.Kv) ! R =
    val b = offsets.length
    val scale = (1.0 / math.sqrt(headDim)).toFloat
    for
      qx <- lin[R](w.q, xn)
      qg <- Tensor.reshape[R](qx, Shape(b, 1, heads, 2 * headDim))
      q1 <- Tensor.slice[R](qg, List(0, 0, 0, 0), List(b, 1, heads, headDim))
      gs <- Tensor.slice[R](qg, List(0, 0, 0, headDim), List(b, 1, heads, 2 * headDim))
      gate <- Tensor.reshape[R](gs, Shape(1, b, heads * headDim))
      qnrm <- Tensor.rmsNorm[R](q1, w.qNorm, eps)
      qt <- Tensor.transpose[R](qnrm, 0, 2, 1, 3)
      q <- Tensor.ropeRows[R](qt, offsets, ropeTheta, ropeDims)
      kx <- lin[R](w.k, xn)
      kr <- Tensor.reshape[R](kx, Shape(b, 1, kvHeads, headDim))
      kn <- Tensor.rmsNorm[R](kr, w.kNorm, eps)
      kt <- Tensor.transpose[R](kn, 0, 2, 1, 3)
      k <- Tensor.ropeRows[R](kt, offsets, ropeTheta, ropeDims)
      vx <- lin[R](w.v, xn)
      vr <- Tensor.reshape[R](vx, Shape(b, 1, kvHeads, headDim))
      v <- Tensor.transpose[R](vr, 0, 2, 1, 3)
      kb <- Tensor.writeRows[R](kv.k, k, offsets)
      vb <- Tensor.writeRows[R](kv.v, v, offsets)
      keys <- Tensor.slice[R](kb, List(0, 0, 0, 0), List(b, kvHeads, offsets.max + 1, headDim))
      values <- Tensor.slice[R](vb, List(0, 0, 0, 0), List(b, kvHeads, offsets.max + 1, headDim))
      a <- Tensor.attendRows[R](q, keys, values, scale, offsets.map(_ + 1))
      at <- Tensor.transpose[R](a, 0, 2, 1, 3)
      af <- Tensor.reshape[R](at, Shape(1, b, heads * headDim))
      sg <- Tensor.sigmoid[R](gate)
      gated <- Tensor.mul[R](af, sg)
      o <- lin[R](w.o, gated)
    yield (o, LayerState.Kv(kb, vb))

  private def blockStacked[R[_]](bl: Block35, x: T, ls: LayerState, offsets: List[Int])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, LayerState) ! R =
    for
      xn <- Tensor.rmsNorm[R](x, bl.inNorm, eps)
      mixed <- (bl.mixer, ls) match
        case (Left(w), l: LayerState.Lin) => linearStacked[R](w, xn, l, offsets.length).map((o, s) => (o, s: LayerState))
        case (Right(w), kv: LayerState.Kv) => fullStacked[R](w, xn, kv, offsets).map((o, s) => (o, s: LayerState))
        case _ => Throws.raise[ShapeError, R](ShapeError("a layer's state is not of its kind"))
      h <- Tensor.add[R](x, mixed._1)
      m <- Tensor.rmsNorm[R](h, bl.postNorm, eps)
      d <- mlp[R](bl.mlp, m, offsets.length)
      out <- Tensor.add[R](h, d)
    yield (out, mixed._2)

  /** a state with layers of its own: a stacked one takes its rows out of the stack (views of it) */
  private def own[R[_]](st: HybridState)(using In[Tensor, R], In[Throws % ShapeError, R]): HybridState ! R =
    st.stack match
      case None => pure(st)
      case Some(s) =>
        def row(t: T, shape: List[Int]): T ! R =
          Tensor.slice[R](t, s.row :: List.fill(shape.length - 1)(0), (s.row + 1) :: shape.tail)
        def dimsOf(t: T): List[Int] = t.shape.dims.map(_.value.get.toInt).toList
        seq[LayerState, R](s.layers.map {
          case LayerState.Kv(k, v) => for k2 <- row(k, dimsOf(k)); v2 <- row(v, dimsOf(v)) yield LayerState.Kv(k2, v2): LayerState
          case LayerState.Lin(c, d) => for c2 <- row(c, dimsOf(c)); d2 <- row(d, dimsOf(d)) yield LayerState.Lin(c2, d2): LayerState
        }).map(ls => HybridState(ls, st.len, st.cap))

  def step[R[_]](ids: T, stIn: HybridState, extra: List[T] = Nil)(using In[Tensor, R], In[Throws % ShapeError, R])
      : (T, HybridState) ! R =
    val n = ids.shape.dims(1).value.get.toInt
    val offset = stIn.len
    for
      st0 <- own[R](stIn)
      st <- ensure[R](st0, offset + n, ids :: extra)
      e <- Tensor.embed[R](ids, embed.w, embed.scales, embed.biases, group, bits)
      _ <- Tensor.sweep[R]((e :: tensors(st) ++ extra)*)
      r <- forward[R](e, Vector(st), Vector(n), extra)
      (h, sts1) = r
      st1 = sts1.head
      last <- if n == 1 then pure(h) else Tensor.slice[R](h, List(0, n - 1, 0), List(1, n, hidden))
      hn <- Tensor.rmsNorm[R](last, norm, eps)
      logits <- lin[R](head, hn)
      _ <- Tensor.sweep[R]((logits :: tensors(st1) ++ extra)*)
    yield (logits, st1.copy(len = offset + n))

  /** B SEQUENCES, ONE TOKEN EACH (SPEC §16, §16.3, §16.4): the rows go through every weight together, and the states
   * are STACKED: what a step returns is rows of one stack (the keys and values [B, ...], each linear layer's
   * convolution window and delta state [B, ...]) that stays as it is while the same sequences go on, the key and value
   * writes in place; a sequence that joins or leaves, or a buffer that must grow, rebuilds the stack once. The states
   * of a step are CONSUMED by the next. */
  def stepMany[R[_]](tokens: Vector[Int], sts0: Vector[HybridState])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Vector[HybridState]) ! R =
    require(tokens.nonEmpty && tokens.length == sts0.length, "one token for each state")
    val count = tokens.length
    if count == 1 then
      Tensor.ids[R](Shape(1, 1), tokens.head).flatMap(ids => step[R](ids, sts0.head).map((l, s) => (l, Vector(s))))
    else
      val offsets = sts0.map(_.len).toList
      val first = sts0.head.stack
      val shared = first.isDefined && sts0.indices.forall(i => sts0(i).stack.exists(s =>
        s.id == first.get.id && s.row == i && s.rows == count)) && sts0.forall(s => s.len + 1 <= s.cap)
      def current: Vector[LayerState] ! R =
        if shared then pure(first.get.layers)
        else
          val target = sts0.map(s => math.max(s.cap, (s.len + 1 + 255) / 256 * 256)).max
          def room(i: Int, sts: Vector[HybridState]): Vector[HybridState] ! R =
            if i == count then pure(sts)
            else ensure[R](sts(i), math.max(sts(i).len + 1, target), held(sts.patch(i, Nil, 1)))
              .flatMap(s => room(i + 1, sts.updated(i, s)))
          for
            owned <- sts0.foldLeft(pure(Vector.empty[HybridState]): Vector[HybridState] ! R)((acc, s) =>
              acc.flatMap(v => own[R](s).map(v :+ _)))
            grown <- room(0, owned)
            ls <- seq[LayerState, R]((0 until layers).toVector.map { i =>
              grown.head.layers(i) match
                case _: LayerState.Kv =>
                  val kvs = grown.map(_.layers(i).asInstanceOf[LayerState.Kv])
                  for k <- Tensor.concat[R](kvs.map(_.k).toList, 0); v <- Tensor.concat[R](kvs.map(_.v).toList, 0)
                  yield LayerState.Kv(k, v): LayerState
                case _: LayerState.Lin =>
                  val ls = grown.map(_.layers(i).asInstanceOf[LayerState.Lin])
                  for c <- Tensor.concat[R](ls.map(_.conv).toList, 0); d <- Tensor.concat[R](ls.map(_.delta).toList, 0)
                  yield LayerState.Lin(c, d): LayerState })
            _ <- Tensor.sweep[R](ls.toList.flatMap(stackTensors)*)
          yield ls
      def layerLoop(i: Int, h: T, ls: Vector[LayerState]): (T, Vector[LayerState]) ! R =
        if i == layers then pure((h, ls))
        else
          blockStacked[R](blocks(i), h, ls(i), offsets).flatMap { (out, l) =>
            val next = ls.updated(i, l)
            Tensor.sweep[R]((out :: next.toList.flatMap(stackTensors))*).flatMap(_ => layerLoop(i + 1, out, next)) }
      for
        ls0 <- current
        ids <- Tensor.ids[R](Shape(1, count), tokens*)
        e <- Tensor.embed[R](ids, embed.w, embed.scales, embed.biases, group, bits)
        _ <- Tensor.sweep[R]((e :: ls0.toList.flatMap(stackTensors))*)
        r <- layerLoop(0, e, ls0)
        (h, ls1) = r
        hn <- Tensor.rmsNorm[R](h, norm, eps)
        logits <- lin[R](head, hn)
        _ <- Tensor.sweep[R]((logits :: ls1.toList.flatMap(stackTensors))*)
        cap = ls1.collectFirst { case LayerState.Kv(k, _) => k.shape.dims(2).value.get.toInt }.getOrElse(0)
        id = HStack.fresh()
      yield (logits, sts0.indices.toVector.map(s =>
        HybridState(Vector.empty, sts0(s).len + 1, cap, Some(HStack(ls1, s, count, id)))))

object Qwen35:
  val P = "language_model.model."

  def load[R[_]](cfg: Qwen35Config, cat: Catalog)(using In[Tensor, R], In[Throws % ShapeError, R]): Qwen35 ! R =
    def w(name: String): T ! R =
      cat.ty(name) match
        case Some(ty) => Tensor.weight[R](name, ty)
        case None => Throws.raise[ShapeError, R](ShapeError(s"the model's files have no tensor $name"))
    def lin(prefix: String): QLinear ! R = linBase(prefix).flatMap(l => Adapter.attach[R](cat, prefix, l))
    def linBase(prefix: String): QLinear ! R =
      val (gs, bs) = cfg.quantized.getOrElse(prefix, (cfg.group, cfg.bits))
      for a <- w(s"$prefix.weight"); b <- w(s"$prefix.scales"); c <- w(s"$prefix.biases") yield QLinear(a, b, c, None, gs, bs)
    def mlpOf(p: String): Either[Dense35, Moe35] ! R =
      if cfg.experts == 0 then
        for g <- lin(s"$p.mlp.gate_proj"); u <- lin(s"$p.mlp.up_proj"); d <- lin(s"$p.mlp.down_proj") yield Left(Dense35(g, u, d))
      else
        for
          r <- lin(s"$p.mlp.gate"); g <- lin(s"$p.mlp.switch_mlp.gate_proj"); u <- lin(s"$p.mlp.switch_mlp.up_proj")
          d <- lin(s"$p.mlp.switch_mlp.down_proj"); sg <- lin(s"$p.mlp.shared_expert.gate_proj")
          su <- lin(s"$p.mlp.shared_expert.up_proj"); sd <- lin(s"$p.mlp.shared_expert.down_proj")
          sr <- lin(s"$p.mlp.shared_expert_gate")
        yield Right(Moe35(r, g, u, d, sg, su, sd, sr))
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
        mlp <- mlpOf(p)
      yield Block35(inN, postN, m, mlp)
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
  /** the tensors of the files the program reads (the others are not loaded: a vision tower, a table on the disk) */
  def loads(name: String): Boolean = true
  /** what serves the rows of the tables that stay on the disk, from the files of `dir` */
  def tier(dir: java.nio.file.Path): WeightSource = WeightSource.none
  def load[R[_]](cat: Catalog)(using In[Tensor, R], In[Throws % ShapeError, R]): Lm ! R

object LmFamily:
  /** the families this program runs, by `model_type` */
  val supported: Set[String] = DecoderConfig.families + "qwen3_5" + "qwen3_5_moe" + "qwen4_moe"

  /** THE MODEL LIBRARY: each `model_type` the standard library runs, and what program runs it */
  val library: Vector[(String, String)] = Vector(
    "qwen3" -> "Decoder: GQA, q/k norm", "qwen2" -> "Decoder: GQA, biases", "llama" -> "Decoder: rope scaling llama3",
    "mistral" -> "Decoder", "phi3" -> "Decoder: fused qkv/gate_up, longrope", "gemma3_text" -> "Decoder: sliding windows, sandwich norms, gelu",
    "olmoe" -> "Decoder + MoE: full-width q/k norm, 64 experts", "qwen3_moe" -> "Decoder + MoE (shared path with olmoe)",
    "mixtral" -> "Decoder + MoE (shared path with olmoe)", "qwen3_5" -> "Qwen35: Gated DeltaNet + attention",
    "qwen3_5_moe" -> "Qwen35 + Moe35", "qwen4_moe" -> "Qwen4")
  /** the family a config.json names: a PROGRAM of the model's own (`okay_program`: {"jar", "class"} — a class
   * extending `LmFamily` with a constructor of the config's text, made by `weft create program`) or a built-in one */
  def parse(configText: String): LmFamily =
    val j = Json.fromText(configText)
    j.field("okay_program") match
      case Some(p) =>
        val jar = java.nio.file.Path.of(p("jar").string)
        Programs.load(jar, p("class").string, configText)
      case None =>
        // a program as DATA: a built-in family with a patch (the same on the JVM and native)
        val patch = j.field("okay_patch").fold(Patch(None, Set.empty, None))(Patch.parse)
        require(patch.layerScale.isEmpty && patch.writes.isEmpty || DecoderConfig.families(j("model_type").string),
          s"layer_scale and writes are for the decoder families, not ${j("model_type").string}")
        Patch(builtin(configText), patch)

  /** the built-in family of the config's `model_type` (a program may delegate to it: it is the architecture's
   * ordinary meaning, with the program's changes around it) */
  def builtin(configText: String): LmFamily =
    val t = Json.fromText(configText)("model_type").string
    if t == "qwen3_5" || t == "qwen3_5_moe" then
      val c = Qwen35Config.parse(configText)
      new LmFamily:
        def eos = c.eos
        def load[R[_]](cat: Catalog)(using In[Tensor, R], In[Throws % ShapeError, R]): Lm ! R = Qwen35.load[R](c, cat)
    else if t == "qwen4_moe" then
      val c = Qwen4Config.parse(configText)
      new LmFamily:
        def eos = c.eos
        def load[R[_]](cat: Catalog)(using In[Tensor, R], In[Throws % ShapeError, R]): Lm ! R = Qwen4.load[R](c, cat)
        override def loads(name: String): Boolean = Qwen4.loaded(name)
        override def tier(dir: java.nio.file.Path): WeightSource =
          TableTier(Located.ofDirectory(dir).filter((k, _) => k.contains(".ngram_embedding.shards.")))
    else
      val c = DecoderConfig.parse(configText)
      new LmFamily:
        def eos = c.eos
        def load[R[_]](cat: Catalog)(using In[Tensor, R], In[Throws % ShapeError, R]): Lm ! R = Decoder.load[R](c, cat)
