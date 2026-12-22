package weft.mlx

import _root_.mlx.{Arr, Dtype, Mlx, Scope}
import weft.*

import java.nio.file.{Files, Path}
import scala.collection.mutable.ArrayBuffer
import scala.jdk.CollectionConverters.*

/** THE MLX BACKEND: the Tensor effect on Apple's MLX. MLX is lazy as the effect is: a node becomes an MLX array
 * (an op in MLX's graph, not yet computed) and a read evaluates it. `sweep` is where memory is given back: it frees
 * every array made since the last sweep that the program does not keep, as mlx-scala's scope per layer does. It
 * COMPUTES the kept values first only when much is pending (`evalAbove` elements made since the last sweep: a
 * long prompt, where holding every layer's intermediates once peaked at 48 GB), not on every sweep: a sweep that
 * waits for the GPU keeps it idle while the CPU builds the next layer (decode ran at half the speed).
 *
 * Weights are arrays of files, loaded once and never freed by a sweep; a declared weight type that does not match
 * its file's is refused at the first ask, naming both. */
final class MlxBackend(weights: Map[String, Arr], weightScope: Scope = new Scope, evalAbove: Long = 16L << 20,
    tier: WeightSource = WeightSource.none, experts: ExpertTier = ExpertTier.none,
    hold: _root_.mlx.llm.BigModel.Hold | Null = null)
    extends Backend:
  Mlx.init()
  private var frame = new Scope
  /** what the program keeps from sweep to sweep (the cache, the hidden states): moved here once, not each sweep */
  private val store = new Scope
  private val stored = scala.collection.mutable.Set.empty[Int]
  /** the Silu nodes, by id, to the id of their input: `silu(g) * u` is one fused kernel (MLX's swiglu) */
  /** the centred norm weights, made once (1 + w in float32) */
  private val centred = scala.collection.mutable.Map.empty[String, Arr]
  /** the rows of fused weights, cut once */
  private val rowsOf = scala.collection.mutable.Map.empty[(String, Int, Int), Arr]
  /** stacked experts, made once */
  private val stacks = scala.collection.mutable.Map.empty[Vector[String], Arr]
  private val siluOf = scala.collection.mutable.Map.empty[Int, Int]
  private val table = ArrayBuffer.empty[Arr | Null]
  /** the ids a sweep may free or keep: not the weights' */
  private val live = ArrayBuffer.empty[Int]
  private var pending = 0L
  /** WEFT_PROFILE=1: the time each kind of node spends in MLX's graph building (not in the GPU), printed at close */
  private val profile = sys.env.contains("WEFT_PROFILE")
  /** a sweep of a small step hands what it keeps to the GPU at once (async), so the GPU computes a layer while the host builds the next: WEFT_ASYNC=0 turns it off */
  private val asyncSweeps = !sys.env.get("WEFT_ASYNC").contains("0")
  /** (CPU ms since the last read, GPU wait ms, rank of what was read) of every read: where a token's time goes */
  private val timeline = scala.collection.mutable.ArrayBuffer.empty[(Double, Double, Int)]
  private var lastRead = System.nanoTime()
  private val spent = scala.collection.mutable.Map.empty[String, Long]
  private val calls = scala.collection.mutable.Map.empty[String, Int]

  private def dt(d: DType): Dtype = d match
    case DType.F32 => Dtype.Float32
    case DType.F16 => Dtype.Float16
    case DType.BF16 => Dtype.BFloat16
    case DType.I32 => Dtype.Int32
    case DType.U32 => Dtype.UInt32
  private def dtOf(d: Dtype): Option[DType] = d match
    case Dtype.Float32 => Some(DType.F32)
    case Dtype.Float16 => Some(DType.F16)
    case Dtype.BFloat16 => Some(DType.BF16)
    case Dtype.Int32 => Some(DType.I32)
    case Dtype.UInt32 => Some(DType.U32)
    case _ => None
  private def dimsOf(s: Shape): Seq[Int] =
    s.concrete.getOrElse(sys.error(s"shape $s is not concrete")).map(_.toInt)
  private def dims(t: T): List[Int] = dimsOf(t.shape).toList
  private def arr(t: T): Arr = table(t.id) match
    case null => throw new IllegalStateException(s"node ${t.id} was swept: the program did not keep it")
    case a => a.nn

  /** RoPE with the angle steps given (no fused kernel takes them): rotate-half over the first `rd` dims as the
   * composition x1·cos − x2·sin, x2·cos + x1·sin with the tables of this step's positions built on the host */
  private def ropeFreqs(x: Arr, d: List[Int], offset: Int, rd: Int, pscale: Float, freqs: Vector[Float], mscale: Float)(
      using Scope): Arr =
    val List(_, h, n, dim) = d: @unchecked
    val half = rd / 2
    val angles = Array.tabulate(n * half)(i => (offset + i / half) * pscale * freqs(i % half).toDouble)
    val cos = Mlx.astype(Mlx.floats(angles.map(a => (math.cos(a) * mscale).toFloat), 1, 1, n, half), x.dtype)
    val sin = Mlx.astype(Mlx.floats(angles.map(a => (math.sin(a) * mscale).toFloat), 1, 1, n, half), x.dtype)
    val x1 = Mlx.slice(x, List(0, 0, 0, 0), List(1, h, n, half))
    val x2 = Mlx.slice(x, List(0, 0, 0, half), List(1, h, n, rd))
    val r1 = Mlx.subtract(Mlx.multiply(x1, cos), Mlx.multiply(x2, sin))
    val r2 = Mlx.add(Mlx.multiply(x2, cos), Mlx.multiply(x1, sin))
    if rd == dim then Mlx.concatenate(List(r1, r2), 3)
    else Mlx.concatenate(List(r1, r2, Mlx.slice(x, List(0, 0, 0, rd), List(1, h, n, dim))), 3)

  def node(e: Expr, ty: Ty): T =
    given Scope = frame
    val t0 = if profile then System.nanoTime() else 0L
    val out = e match
      case Expr.Const(data, shape) => Mlx.floats(data.toArray, dimsOf(shape)*)
      case Expr.Ids(data, shape) => Mlx.ints(data.toArray, dimsOf(shape)*)
      case Expr.Resident(w, alpha) =>
        val e = dimsOf(ty.shape).last
        val flags = names.get(w.id).collect { case expertName(prefix, _) => prefix }.flatMap(experts.residents)
        Mlx.floats(Array.tabulate(e)(i => if flags.exists(_(i)) then 1f + alpha else 1f), 1, 1, e)
      case Expr.Zeros(t) => Mlx.zeros(dimsOf(t.shape), dt(t.dtype))
      case Expr.Weight(name, t) => { names(table.length) = name; weight(name, t) }
      case Expr.WeightStack(names, one) => stacks.getOrElseUpdate(names, {
        given Scope = weightScope
        val d = dimsOf(one.shape).toList
        Mlx.concatenate(names.map(n => Mlx.reshape(weight(n, one), (1 :: d)*)).toList, 0).eval()
      })
      case Expr.WeightRows(name, full, from, to) => rowsOf.getOrElseUpdate((name, from, to), {
        given Scope = weightScope
        val d = dimsOf(full.shape).toList
        Mlx.slice(weight(name, full), from :: d.tail.map(_ => 0), to :: d.tail).eval()
      })
      case Expr.CentredWeight(name, t) => centred.getOrElseUpdate(name, {
        given Scope = weightScope
        Mlx.add(Mlx.astype(weight(name, t), Dtype.Float32), Mlx.scalar(1f)).eval()
      })
      case Expr.Add(a, b) => Mlx.add(arr(a), arr(b))
      case Expr.Mul(a, b) =>
        if siluOf.contains(a.id) then Mlx.swiglu(arr(T(siluOf(a.id), a.ty)), arr(b))
        else Mlx.multiply(arr(a), arr(b))
      case Expr.Silu(x) => { val s = Mlx.silu(arr(x)); siluOf(table.length) = x.id; s }
      case Expr.GeluApprox(x) =>
        val v = arr(x)
        val cube = Mlx.multiply(Mlx.multiply(v, v), v)
        val inner = Mlx.multiply(Mlx.add(v, Mlx.multiply(cube, typed(0.044715f, v.dtype))), typed(1.5957691216f, v.dtype))
        Mlx.multiply(v, Mlx.sigmoid(inner))
      case Expr.Relu(x) => Mlx.maximum(arr(x), typed(0f, dt(x.dtype)))
      case Expr.Softmax(x) => Mlx.softmax(arr(x), -1)
      case Expr.RmsNorm(x, w, eps) => Mlx.rmsNorm(arr(x), arr(w), eps)
      case Expr.MatMul(a, b) => Mlx.matmul(arr(a), arr(b))
      case Expr.QMatMul(x, w, s, b, group, bits) =>
        Mlx.quantizedMatmul(arr(x), arr(w), arr(s), arr(b), transpose = true, group, bits)
      case Expr.Embed(ids, w, s, b, group, bits) =>
        val i = arr(ids)
        Mlx.dequantize(Mlx.take(arr(w), i, 0), Mlx.take(arr(s), i, 0), Mlx.take(arr(b), i, 0), group, bits)
      case Expr.Reshape(x, shape) => Mlx.reshape(arr(x), dimsOf(shape)*)
      case Expr.Transpose(x, perm) => Mlx.transpose(arr(x), perm*)
      case Expr.Slice(x, start, stop) => Mlx.slice(arr(x), start, stop)
      case Expr.Concat(xs, axis) => Mlx.concatenate(xs.map(arr), axis)
      case Expr.SliceUpdate(dst, up, start) =>
        Mlx.sliceUpdate(arr(dst), arr(up), start, start.zip(dims(up)).map(_ + _))
      case Expr.Rope(x, offset, base, rd, sc, freqs, ms) =>
        if freqs.isEmpty then Mlx.rope(arr(x), if rd == 0 then dims(x).last else rd, false, base, sc, offset)
        else ropeFreqs(arr(x), dims(x), offset, if rd == 0 then dims(x).last else rd, sc, freqs, ms)
      case Expr.AttentionMask(q, k, v, scale, mask) =>
        Mlx.attentionMasked(arr(q), arr(k), arr(v), scale, Mlx.greater(arr(mask), typed(0.5f, Dtype.Float32)))
      case Expr.Take(x, idx, axis) => Mlx.take(arr(x), arr(idx), axis)
      case Expr.BlockMask(picked, bounds, ratio, len) => blockMask(arr(picked), arr(bounds), ratio, len, dims(picked)(1), dims(picked)(2))
      case Expr.Sigmoid(x) => Mlx.sigmoid(arr(x))
      case Expr.Div(a, b) => Mlx.divide(arr(a), arr(b))
      case Expr.Sum(x, axis, keep) => Mlx.sum(arr(x), axis, keep)
      case Expr.TopK(x, k) =>
        val d = dims(x)
        val e = d.last
        Mlx.astype(Mlx.slice(Mlx.argpartition(arr(x), e - k, -1), d.map(_ => 0).dropRight(1) :+ (e - k), d), Dtype.Int32)
      case Expr.TakeAlong(x, idx) => Mlx.takeAlong(arr(x), arr(idx), -1)
      case Expr.GatherQMatMul(x, w, s, b, idx, group, bits) =>
        hotExperts(x, w, idx, group, bits).getOrElse(gatherExperts(x, w, s, b, idx, group, bits))
      case Expr.Scale(x, by) => Mlx.multiply(arr(x), typed(by, arr(x).dtype))
      case Expr.Cast(x, to) => Mlx.astype(arr(x), dt(to))
      case Expr.Conv1d(x, w, dil) => Mlx.conv1d(arr(x), arr(w), dilation = dil, groups = dims(x).last)
      case Expr.SignedSqrt(x, floor) =>
        val v = arr(x)
        val zero = Mlx.multiply(v, typed(0f, v.dtype))
        val f = typed(floor, v.dtype)
        Mlx.where(Mlx.greater(v, zero), Mlx.sqrt(Mlx.maximum(v, f)),
          Mlx.where(Mlx.greater(zero, v), Mlx.negative(Mlx.sqrt(Mlx.maximum(Mlx.negative(v), f))), zero))
      case Expr.QRows(table, idx, width, group, bits, shardRows) =>
        val a0 = System.nanoTime()
        val ids = arr(idx).toInts
        val a1 = System.nanoTime()
        val rows = tier.rows(table, ids.toVector, width, group, bits, shardRows)
        val a2 = System.nanoTime()
        val data = rows.map(_.toFloat).toArray
        val made = Mlx.astype(Mlx.floats(data, dims(idx) :+ width: _*), Dtype.BFloat16)
        if profile then
          for (k, v) <- Seq("(rows: ids)" -> (a1 - a0), "(rows: tier read)" -> (a2 - a1), "(rows: upload)" -> (System.nanoTime() - a2)) do
            spent(k) = spent.getOrElse(k, 0L) + v; calls(k) = calls.getOrElse(k, 0) + 1
        made
      case Expr.DecayGate(al, a, d) => Mlx.computeG(arr(al), arr(a), arr(d))
      case Expr.Normalize(x, eps) => Mlx.rmsNorm(arr(x), Mlx.none, eps)
      case Expr.SiluGate(h, g, x) => Mlx.preciseSwiglu(arr(h), arr(g), arr(x))
      case Expr.DeltaRule(q, k, v, g, b, s) => delta(List(q, k, v, g, b, s))(0)
      case Expr.DeltaState(q, k, v, g, b, s) => delta(List(q, k, v, g, b, s))(1)
      case Expr.Attention(q, k, v, scale, causal) =>
        Mlx.attention(arr(q), arr(k), arr(v), scale, causal && dims(q)(2) > 1)
      case Expr.RopeRows(x, offsets, base, rd) =>
        Mlx.ropeDynamic(arr(x), if rd == 0 then dims(x).last else rd, false, base, 1f, rowInts(offsets))
      case Expr.WriteRows(dst, src, pos) => writeRows(dst, src, pos)
      case Expr.AttendRows(q, k, v, scale, lens) =>
        Mlx.attentionMasked(arr(q), arr(k), arr(v), scale, rowMask(lens, dims(k)(2), write = false))
      case Expr.ArgMax(x) => Mlx.astype(Mlx.argmax(arr(x), -1), Dtype.Int32)
      case Expr.Sample(x, temperature, topK, topP, seed) => sample(arr(x), temperature, topK, topP, seed, ty)
    if profile then { val k = e.productPrefix; spent(k) = spent.getOrElse(k, 0L) + System.nanoTime() - t0; calls(k) = calls.getOrElse(k, 0) + 1 }
    table += out
    val id = table.length - 1
    e match
      case Expr.Weight(_, _) | Expr.CentredWeight(_, _) | Expr.WeightRows(_, _, _, _) | Expr.WeightStack(_, _) =>
      case _ =>
        live += id
        // a view (a slice, a reshape, a transpose) allocates nothing: counting a cache's slice every layer made a long
        // context evaluate (a GPU wait) after every layer instead of once a token
        e match
          case Expr.Slice(_, _, _) | Expr.Reshape(_, _) | Expr.Transpose(_, _) =>
          case _ => pending += dimsOf(ty.shape).foldLeft(1L)(_ * _)
    T(id, ty)

  /** the weights' names by node id: which tensor a node is (a hot layer is recognised by its weights) */
  private val names = scala.collection.mutable.Map.empty[Int, String]
  private val expertName = """(.*\.switch_mlp)\.(gate_proj|up_proj|down_proj)\.weight""".r
  /** the slots of a layer's picks, by the node of the picks: the layer's three matmuls share one read */
  private val slotMemo = scala.collection.mutable.Map.empty[Int, Option[(Vector[Arr], Arr)]]

  /** a decode step's picks on the hot experts: the picks come to the host (the router waits), the missing experts are
   * read in, the matmul runs on the slot buffers with the ids mapped to their slots */
  private def hotExperts(x: T, w: T, idx: T, group: Int, bits: Int)(using Scope): Option[Arr] =
    val List(_, n, _, _, _) = dims(x): @unchecked
    val topk = dims(idx).last
    names.get(w.id) match
      case Some(expertName(prefix, proj)) if experts.active && n * topk < 64 =>
        val resident = slotMemo.getOrElseUpdate(idx.id,
          experts.resident(prefix, arr(idx).toInts).map((bufs, slots) =>
            // the frame, not the store: a step's arrays go at the next sweep, as the memo does. In the store they stayed
            // for good, two a layer a token, until Metal had no event left to give
            (bufs, Mlx.astype(Mlx.ints(slots, 1, n, topk)(using frame), Dtype.UInt32)(using frame))))
        resident.map { (bufs, slotIds) =>
          val at = 3 * List("gate_proj", "up_proj", "down_proj").indexOf(proj)
          Mlx.gatherQmm(arr(x), bufs(at), bufs(at + 1), bufs(at + 2), slotIds, transpose = true, group, bits, false) }
      case _ => None

  /** the experts' matmul. A step's few picks go as they are; many rows (n·k ≥ 64, a prompt) go sorted by expert so each
   * expert's weights are read once (mlx_lm's `_gather_sort`), the same numbers */
  private def gatherExperts(x: T, w: T, s: T, b: T, idx: T, group: Int, bits: Int)(using Scope): Arr =
    val List(_, n, jx, _, kk) = dims(x): @unchecked
    val topk = dims(idx).last
    val ids = Mlx.astype(arr(idx), Dtype.UInt32)
    def at(rows: Arr, i: Arr, sorted: Boolean) =
      Mlx.gatherQmm(rows, arr(w), arr(s), arr(b), i, transpose = true, group, bits, sorted)
    if n * topk < 64 then at(arr(x), ids, false)
    else
      val flat = Mlx.reshape(ids, n * topk)
      val order = Mlx.argsort(flat, 0)
      val inverse = Mlx.argsort(order, 0)
      val rows =
        if jx == 1 then Mlx.take(Mlx.reshape(arr(x), n, 1, kk), Mlx.floorDivide(order, Mlx.astype(Mlx.int(topk), order.dtype)), 0)
        else Mlx.take(Mlx.reshape(arr(x), n * topk, 1, kk), order, 0)
      val y = at(rows, Mlx.take(flat, order, 0), true)
      Mlx.reshape(Mlx.take(y, inverse, 0), 1, n, topk, 1, y.dim(-1))

  /** a constant at an array's type, made and evaluated once for the run: an `astype` of a scalar a node is a kernel a node
   * (mlx-scala's lesson) */
  private val scalars = scala.collection.mutable.Map.empty[(Float, Dtype), Arr]
  private def typed(v: Float, d: Dtype): Arr = scalars.getOrElseUpdate((v, d), {
    val a = Mlx.astype(Mlx.scalar(v)(using store), d)(using store)
    Mlx.evalAll(Seq(a))
    a })
  /** the per-row positions of a batched step (SPEC §16.2), made once and shared by all layers: an Int32 array [B], and the
   * boolean masks built from them on the host (a write mask [B, 1, cap, 1]: position == pos(b); a read mask
   * [B, 1, 1, cap]: position < len(b)). A step's lists differ from the last one's, so a few are kept and the oldest freed */
  private val rowArrays = scala.collection.mutable.LinkedHashMap.empty[(List[Int], Int, Int), Arr]
  private def rowKept(key: (List[Int], Int, Int))(make: => Arr): Arr =
    rowArrays.getOrElse(key, {
      val a = make
      Mlx.evalAll(Seq(a))
      rowArrays(key) = a
      if rowArrays.size > 96 then { val old = rowArrays.head; rowArrays.remove(old._1); store.release(old._2) }
      a })
  private def rowInts(xs: List[Int]): Arr = rowKept((xs, 0, 0))(Mlx.ints(xs.toArray, xs.length)(using store))
  private def rowMask(xs: List[Int], cap: Int, write: Boolean): Arr = rowKept((xs, cap, if write then 1 else 2)) {
    given tmp: Scope = new Scope
    val b = xs.length
    val data = Array.tabulate(b * cap)(i => if write then (if i % cap == xs(i / cap) then 1 else 0) else (if i % cap < xs(i / cap) then 1 else 0))
    val shape = if write then Seq(b, 1, cap, 1) else Seq(b, 1, 1, cap)
    val m = Mlx.greater(Mlx.ints(data, shape*), Mlx.int(0))
    Mlx.evalAll(Seq(m))
    m.moveTo(store)
    tmp.close()
    m }
  /** WriteRows CONSUMES its buffer (SPEC §16.3): row b of `src` is written into the buffer at `pos(b)` in place, when MLX
   * can (the buffer's data held by this op alone: an update of a buffer of 67 MB took 52 us, a copy 500), so the program
   * gives `dst` up: it must not read it again. A chain of single-row updates, each intermediate let go of at once */
  private def writeRows(dst: T, src: T, pos: List[Int])(using outer: Scope): Arr =
    val h = dims(dst)(1)
    val d = dims(dst).last
    val s = arr(src)
    val first = arr(dst)
    val tmp = new Scope
    var x = first
    pos.indices.foreach { i =>
      val row = Mlx.slice(s, Seq(i, 0, 0, 0), Seq(i + 1, h, 1, d))(using tmp)
      val y = Mlx.sliceUpdate(x, row, Seq(i, 0, pos(i), 0), Seq(i + 1, h, pos(i) + 1, d))(using tmp)
      if i > 0 then tmp.release(x)
      x = y }
    // the program's own handle on the old buffer goes: the graph alone holds it, and the first update may take it over
    if stored.remove(dst.id) then store.release(first) else outer.release(first)
    table(dst.id) = null
    x.moveTo(outer)
    tmp.close()
    x
  private val counts = scala.collection.mutable.Map.empty[Int, Arr]
  private def count(n: Int): Arr = counts.getOrElseUpdate(n, { val a = Mlx.int(n)(using store); Mlx.evalAll(Seq(a)); a })

  /** the delta rule's kernel runs once for a node pair (y, state) of the same inputs: the outputs kept until the sweep */
  private val deltaMemo = scala.collection.mutable.Map.empty[List[Int], Vector[Arr]]
  private def delta(in: List[T])(using Scope): Vector[Arr] = deltaMemo.getOrElseUpdate(in.map(_.id), {
    val List(q, k, v, g, b, s) = in: @unchecked
    val List(bn, n, hk, dk) = dims(q): @unchecked
    val List(_, _, hv, dv) = dims(v): @unchecked
    val t = arr(q).dtype
    val packed = dk == 128 && dv % 8 == 0
    val stateShape = Seq(bn, hv, dv, dk)
    (if packed then DeltaKernels.packed else DeltaKernels.general)(
      Seq(arr(q), arr(k), arr(v), arr(g), arr(b), arr(s), count(n)), Seq(Seq(bn, n, hv, dv), stateShape),
      Seq(t, Dtype.Float32), if packed then (32, dv / 8, bn * hv) else (32, dv, bn * hv), if packed then (32, 2, 1) else (32, 4, 1),
      Seq("InT" -> t, "StT" -> Dtype.Float32, "Dk" -> dk, "Dv" -> dv, "Hk" -> hk, "Hv" -> hv))
  })

  /** a draw from the logits: temperature, then the topK likeliest, then the smallest set reaching topP (as mlx-scala's
   * `Sampling`: argpartition, sort, cumulative probability), the random generator seeded by `seed` */
  private def sample(x: Arr, temperature: Float, topK: Int, topP: Float, seed: Int, ty: Ty)(using Scope): Arr =
    val v = x.dim(-1)
    val m = x.shape.product / v
    val l = Mlx.reshape(Mlx.astype(x, Dtype.Float32), m, v)
    val out =
      if temperature <= 0 then Mlx.reshape(Mlx.argmax(l, -1), m)
      else
        Mlx.randomSeed(seed.toLong)
        val inv = Mlx.scalar(1f / temperature)
        if topK <= 0 && topP >= 1 then Mlx.reshape(Mlx.categorical(Mlx.multiply(l, inv), -1), m)
        else
          val (cand0, ids0) =
            if topK > 0 && topK < v then
              val ids = Mlx.slice(Mlx.argpartition(Mlx.negative(l), topK - 1, -1), Seq(0, 0), Seq(m, topK))
              (Mlx.takeAlong(l, ids, -1), ids)
            else
              val ids = Mlx.argsort(Mlx.negative(l), -1)
              (Mlx.takeAlong(l, ids, -1), ids)
          val order = Mlx.argsort(Mlx.negative(cand0), -1)
          val cand = Mlx.takeAlong(cand0, order, -1)
          val ids = Mlx.takeAlong(ids0, order, -1)
          val kept =
            if topP >= 1 then cand
            else
              val probs = Mlx.softmax(Mlx.multiply(cand, inv), -1)
              val before = Mlx.subtract(Mlx.cumsum(probs, -1), probs)
              Mlx.where(Mlx.greater(before, Mlx.scalar(topP)), Mlx.scalar(Float.NegativeInfinity), cand)
          val choice = Mlx.reshape(Mlx.categorical(Mlx.multiply(kept, inv), -1), m, 1)
          Mlx.reshape(Mlx.takeAlong(ids, choice, -1), m)
    Mlx.reshape(Mlx.astype(out, Dtype.Int32), dimsOf(ty.shape)*)

  /** the sparse selection's mask, built on the device from the compact host data (as mlx-scala's `sparseMask`) */
  private def blockMask(picked: Arr, bounds: Arr, ratio: Int, len: Int, n: Int, b: Int)(using Scope): Arr =
    val perToken = Mlx.reshape(Mlx.multiply(Mlx.expandDims(picked, -1), Mlx.floats(Array.fill(ratio)(1f), 1, 1, 1, ratio)),
      1, n, b * ratio)
    val selected = if len > b * ratio then Mlx.concatenate(Seq(perToken, Mlx.zeros(Seq(1, n, len - b * ratio), Dtype.Float32)), -1)
      else perToken
    def column(c: Int) = Mlx.reshape(Mlx.slice(bounds, Seq(0, c), Seq(n, c + 1)), 1, n, 1)
    val tokens = Mlx.ints(Array.tabulate(len)(identity), 1, 1, len)
    val one = Mlx.scalar(1f)
    val causal = Mlx.astype(Mlx.greater(column(0), tokens), Dtype.Float32)
    val inTail = Mlx.multiply(Mlx.subtract(one, Mlx.astype(Mlx.greater(column(1), tokens), Dtype.Float32)), causal)
    val sparse = Mlx.astype(column(2), Dtype.Float32)
    val sparseAttend = Mlx.astype(Mlx.greater(Mlx.add(selected, inTail), Mlx.scalar(0.5f)), Dtype.Float32)
    val attend = Mlx.add(Mlx.multiply(Mlx.subtract(one, sparse), causal), Mlx.multiply(sparse, sparseAttend))
    Mlx.reshape(Mlx.astype(Mlx.greater(attend, Mlx.scalar(0.5f)), Dtype.Float32), 1, 1, n, len)

  /** a weight of the files, its type checked against the one the program declared */
  private def weight(name: String, ty: Ty)(using Scope): Arr =
    val a = weights.getOrElse(name, throw new NoSuchElementException(s"no weight $name in the model's files"))
    val declared = (ty.dtype, dimsOf(ty.shape).toVector)
    val found = (dtOf(a.dtype), a.shape)
    if found._1.contains(declared._1) && found._2 == declared._2 then a
    else throw new IllegalArgumentException(
      s"weight $name: the program declares ${ty.dtype} ${declared._2.mkString("x")}, the file has " +
        s"${a.dtype} ${found._2.mkString("x")}")

  def read(t: T): Vector[Float] =
    given Scope = frame
    // a transposed array is a view over the same buffer: made contiguous first, or `toFloats` reads it as stored
    Mlx.contiguous(Mlx.astype(arr(t), Dtype.Float32)).toFloats.toVector
  def readInts(t: T): Vector[Int] =
    given Scope = frame
    val r0 = if profile then System.nanoTime() else 0L
    val r =     Mlx.contiguous(Mlx.astype(arr(t), Dtype.Int32)).toInts.toVector
    if profile then { spent("(readInts = GPU wait)") = spent.getOrElse("(readInts = GPU wait)", 0L) + System.nanoTime() - r0; calls("(readInts = GPU wait)") = calls.getOrElse("(readInts = GPU wait)", 0) + 1 }
    if profile then
      val now = System.nanoTime()
      timeline += (((r0 - lastRead) / 1e6, (now - r0) / 1e6, t.shape.rank))
      lastRead = now
    r

  override def save(path: String, named: List[(String, T)]): Unit =
    val arrays = named.map((n, t) => n -> Mlx.contiguous(arr(t))(using frame))
    Mlx.evalAll(arrays.map(_._2))
    Mlx.saveSafetensors(path, arrays)

  override def load(path: String): List[(String, T)] =
    given Scope = frame
    Mlx.loadSafetensors(path).toList.sortBy(_._1).map { (name, a) =>
      val ty = Ty(dtOf(a.dtype).getOrElse(sys.error(s"$path: $name has a type Weft does not use (${a.dtype})")),
        Shape(a.shape.map(d => Dim.lit(d.toLong)).toList))
      table += a
      val id = table.length - 1
      live += id
      name -> T(id, ty)
    }

  /** tensors the host holds beyond the program's sweeps (the states of requests waiting or cached, SPEC §16): every sweep keeps them */
  @volatile var pinned: List[T] = Nil

  def sweep(keep: List[T]): Unit =
    val s0 = if profile then System.nanoTime() else 0L
    try sweep0(if pinned.isEmpty then keep else keep ++ pinned) finally if profile then { spent("(sweep)") = spent.getOrElse("(sweep)", 0L) + System.nanoTime() - s0; calls("(sweep)") = calls.getOrElse("(sweep)", 0) + 1 }

  private def sweep0(keep: List[T]): Unit =
    val keepIds = keep.map(_.id).toSet
    val newlyKept = live.filter(keepIds.contains)
    if pending > evalAbove then
      Mlx.evalAll((newlyKept ++ stored.toList).map(i => table(i).nn).toList)
    else if asyncSweeps then newlyKept.foreach(i => table(i).nn.evalAsync())
    // kept before and not now: freed; kept now and new: moved to the store; everything else of the frame: freed
    stored.filterNot(keepIds.contains).toList.foreach { i =>
      store.release(table(i).nn)
      table(i) = null
      stored -= i }
    newlyKept.foreach { i => table(i).nn.moveTo(store); stored += i }
    live.foreach(i => if !keepIds.contains(i) then { table(i) = null; siluOf -= i })
    deltaMemo.clear()
    slotMemo.clear()
    live.clear()
    pending = 0L
    frame.close()
    frame = new Scope

  def close(): Unit =
    if profile then System.err.println("[timeline] (cpu ms, wait ms, rank): " + timeline.takeRight(12).map((c, w, r) => f"$c%.1f/$w%.1f/$r").mkString("  "))
    if profile then spent.toList.sortBy(-_._2).take(14).foreach((k, v) => System.err.println(f"[profile] $k%-16s ${calls(k)}%7d nodes ${v / 1e6}%8.1f ms ${v / 1e3 / calls(k)}%6.1f us each"))
    experts.close()
    frame.close()
    store.close()
    weightScope.close()
    if hold != null then hold.close()

object MlxBackend:
  /** the tensors of a model directory (its .safetensors files), loaded and computed. `keep`: the tensors loaded (a table that stays on the disk is not); `tier`: what serves the rows of the others */
  def fromDirectory(dir: Path, keep: String => Boolean = _ => true, tier: WeightSource = WeightSource.none): MlxBackend =
    Mlx.init()
    val scope = new Scope
    // one big model at a time on the machine (mlx-scala BigModel): refused here if another process holds the lock
    val hold = _root_.mlx.llm.BigModel.acquire(dir, dir.toString)
    val files = Files.list(dir).iterator.asScala.filter(_.getFileName.toString.endsWith(".safetensors")).toVector.sorted
    require(files.nonEmpty, s"$dir has no .safetensors files")
    // mapped (not read): the file's pages are shared with every other process running the same model (okay-mlx)
    val all = files.flatMap(f => _root_.mlx.llm.SafeTensors.load(f, _root_.mlx.llm.SafeTensors.mappedByDefault)(using scope)).toMap
    val (loaded, left) = all.partition((k, _) => keep(k))
    left.values.foreach(scope.release)
    MlxBackend(loaded, scope, tier = tier, hold = hold)
