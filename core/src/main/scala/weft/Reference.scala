package weft

/** where the reference handler gets the tensors of a model's files, by name (checked against the declared type) */
trait WeightSource:
  def load(name: String, ty: Ty): Vector[Double]
  /** rows of a quantized table kept on its tier, dequantized (`Expr.QRows`): only the rows asked for are read */
  def rows(table: String, idx: Vector[Int], width: Int, group: Int, bits: Int, shardRows: Int): Vector[Double] =
    throw new NoSuchElementException(s"no tier for the table $table")

object WeightSource:
  val none: WeightSource = (name, _) => throw new NoSuchElementException(s"no weights given, asked for $name")
  def of(m: Map[String, Vector[Double]]): WeightSource =
    (name, _) => m.getOrElse(name, throw new NoSuchElementException(s"no weight $name"))

/** the meaning of each operation: arithmetic over row-major vectors, in doubles. Exact in the sense of the SPEC §9:
 * this is the oracle every kernel is checked against, so it favours being obviously right over being fast. */
object Reference:
  private def sizes(t: T, env: Map[String, Long]): List[Int] =
    t.shape.bind(env).concrete match
      case Some(ds) => ds.map(_.toInt)
      case None => throw new IllegalArgumentException(s"shape ${t.shape} has a dimension not bound in $env")

  private def strides(ds: List[Int]): List[Int] = ds.scanRight(1)(_ * _).tail

  def eval(e: Expr, in: List[Vector[Double]], env: Map[String, Long], weights: WeightSource): Vector[Double] =
    (e, in) match
      case (Expr.Const(data, _), _) => data.map(_.toDouble)
      case (Expr.Ids(data, _), _) => data.map(_.toDouble)
      case (Expr.Resident(experts, _), _) => Vector.fill(experts.shape.bind(env).concrete.get.head.toInt)(1.0)
      case (Expr.Zeros(ty), _) => Vector.fill(ty.shape.bind(env).concrete.get.product.toInt)(0.0)
      case (Expr.Weight(name, ty), _) => weights.load(name, ty)
      case (Expr.WeightStack(names, one), _) => names.flatMap(n => weights.load(n, one))
      case (Expr.WeightRows(name, full, from, to), _) =>
        val per = full.shape.bind(env).concrete.get.drop(1).product.toInt
        weights.load(name, full).slice(from * per, to * per)
      case (Expr.CentredWeight(name, ty), _) => weights.load(name, ty).map(_ + 1.0)
      case (Expr.Add(_, _), List(a, b)) =>
        if b.length == a.length then a.zip(b).map(_ + _) else a.indices.map(i => a(i) + b(i % b.length)).toVector
      case (Expr.Mul(ta, tb), List(a, b)) => bcast(sizes(ta, env), sizes(tb, env), a, b)(_ * _)
      case (Expr.Div(ta, tb), List(a, b)) => bcast(sizes(ta, env), sizes(tb, env), a, b)(_ / _)
      case (Expr.Sum(tx, axis, _), List(x)) =>
        val ds = sizes(tx, env)
        val (outer, n, inner) = (ds.take(axis).product, ds(axis), ds.drop(axis + 1).product)
        Vector.tabulate(outer * inner)(i => (0 until n).map(j => x((i / inner) * n * inner + j * inner + i % inner)).sum)
      case (Expr.TopK(tx, k), List(x)) =>
        val e = sizes(tx, env).last
        rows(x, e).flatMap(r => r.indices.sortBy(i => (-r(i), i)).take(k).map(_.toDouble))
      case (Expr.TakeAlong(tx, ti), List(x, idx)) =>
        val e = sizes(tx, env).last
        val k = sizes(ti, env).last
        Vector.tabulate(idx.length)(i => x((i / k) * e + idx(i).toInt))
      case (Expr.GatherQMatMul(tx, tw, _, _, ti, group, bits), List(x, w, s, b, idx)) =>
        val List(_, n, jj, _, kk) = sizes(tx, env): @unchecked
        val List(e, nn, kp) = sizes(tw, env): @unchecked
        val topk = sizes(ti, env).last
        val gpr = kk / group
        Vector.tabulate(n * topk * nn) { o =>
          val (tok, j, r) = (o / (topk * nn), (o / nn) % topk, o % nn)
          val ex = idx(tok * topk + j).toInt
          val deq = dequant(w.slice(ex * nn * kp, (ex + 1) * nn * kp), s.slice(ex * nn * gpr, (ex + 1) * nn * gpr),
            b.slice(ex * nn * gpr, (ex + 1) * nn * gpr), nn, kk, group, bits)
          val xo = (tok * jj + (if jj == 1 then 0 else j)) * kk
          (0 until kk).map(c => deq(r * kk + c) * x(xo + c)).sum }
      case (Expr.GeluApprox(_), List(x)) =>
        x.map(v => v * (1.0 / (1.0 + math.exp(-2 * math.sqrt(2 / math.Pi) * (v + 0.044715 * v * v * v)))))
      case (Expr.Silu(_), List(x)) => x.map(v => v / (1.0 + math.exp(-v)))
      case (Expr.Relu(_), List(x)) => x.map(v => math.max(v, 0.0))
      case (Expr.Softmax(t), List(x)) =>
        val d = sizes(t, env).last
        rows(x, d).flatMap { row =>
          val mx = row.max
          val ex = row.map(v => math.exp(v - mx))
          val s = ex.sum
          ex.map(_ / s) }
      case (Expr.RmsNorm(t, _, eps), List(x, w)) =>
        val d = sizes(t, env).last
        rows(x, d).flatMap { row =>
          val scale = 1.0 / math.sqrt(row.map(v => v * v).sum / d + eps)
          row.zip(w).map((v, g) => v * scale * g) }
      case (Expr.MatMul(ta, tb), List(a, b)) =>
        val da = sizes(ta, env)
        val db = sizes(tb, env)
        val (m, k, n) = (da(da.length - 2), da.last, db.last)
        val batch = da.dropRight(2).product
        Vector.tabulate(batch * m * n) { i =>
          val (bt, r, c) = (i / (m * n), (i / n) % m, i % n)
          var s = 0.0
          var j = 0
          while j < k do { s += a((bt * m + r) * k + j) * b((bt * k + j) * n + c); j += 1 }
          s }
      case (Expr.QMatMul(tx, tw, _, _, group, bits), List(x, w, s, b)) =>
        val dw = sizes(tw, env)
        val (n, k) = (dw(0), dw(1) * 32 / bits)
        val deq = dequant(w, s, b, n, k, group, bits)
        val rowsOfX = x.length / k
        Vector.tabulate(rowsOfX * n) { i =>
          val (r, c) = (i / n, i % n)
          var acc = 0.0
          var j = 0
          while j < k do { acc += x(r * k + j) * deq(c * k + j); j += 1 }
          acc }
      case (Expr.Embed(ti, tw, _, _, group, bits), List(ids, w, s, b)) =>
        val dw = sizes(tw, env)
        val (n, k) = (dw(0), dw(1) * 32 / bits)
        val deq = dequant(w, s, b, n, k, group, bits)
        ids.flatMap(id => deq.slice(id.toInt * k, (id.toInt + 1) * k))
      case (Expr.Reshape(_, _), List(x)) => x
      case (Expr.Transpose(tx, perm), List(x)) =>
        val ds = sizes(tx, env)
        val st = strides(ds)
        val outDims = perm.map(ds)
        val outSt = strides(outDims)
        Vector.tabulate(x.length) { i =>
          // the multi-index of output element i, then the input offset
          val idx = outSt.zip(outDims).map((s, d) => (i / s) % d)
          x(perm.indices.map(p => idx(p) * st(perm(p))).sum) }
      case (Expr.Slice(tx, start, stop), List(x)) =>
        val ds = sizes(tx, env)
        val st = strides(ds)
        val outDims = start.zip(stop).map((a, b) => b - a)
        val outSt = strides(outDims)
        Vector.tabulate(outDims.product) { i =>
          val idx = outSt.zip(outDims).map((s, d) => (i / s) % d)
          x(idx.indices.map(p => (idx(p) + start(p)) * st(p)).sum) }
      case (Expr.Concat(ts, axis), parts) =>
        val dimsOf = ts.map(sizes(_, env))
        val outer = dimsOf.head.take(axis).product
        val chunks = parts.zip(dimsOf).map((p, ds) => (p, ds.drop(axis).product))
        Vector.tabulate(outer)(o => chunks.flatMap((p, c) => p.slice(o * c, (o + 1) * c))).flatten
      case (Expr.SliceUpdate(td, tu, start), List(dst, up)) =>
        val ds = sizes(td, env)
        val us = sizes(tu, env)
        val st = strides(ds)
        val ust = strides(us)
        val out = dst.toArray
        up.indices.foreach { i =>
          val idx = ust.zip(us).map((s, d) => (i / s) % d)
          out(idx.indices.map(p => (idx(p) + start(p)) * st(p)).sum) = up(i) }
        out.toVector
      case (Expr.Rope(tx, offset, base, dims, pscale, freqs, mscale), List(x)) =>
        val List(_, h, n, d) = sizes(tx, env): @unchecked
        val rd = if dims == 0 then d else dims
        val half = rd / 2
        Vector.tabulate(x.length) { i =>
          val (hd, pos, j) = (i / (n * d), (i / d) % n, i % d)
          val base0 = (hd * n + pos) * d
          if j >= rd then x(i)
          else
            val jj = j % half
            val step = if freqs.isEmpty then math.pow(base.toDouble, -2.0 * jj / rd) else freqs(jj).toDouble
            val theta = (offset + pos) * pscale * step
            val (c, s) = (math.cos(theta) * mscale, math.sin(theta) * mscale)
            val (x1, x2) = (x(base0 + jj), x(base0 + jj + half))
            if j < half then x1 * c - x2 * s else x1 * s + x2 * c }
      case (Expr.Scale(_, by), List(x)) => x.map(_ * by)
      case (Expr.Sigmoid(_), List(x)) => x.map(v => 1.0 / (1.0 + math.exp(-v)))
      case (Expr.Cast(_, _), List(x)) => x
      case (Expr.Conv1d(tx, tw, dil), List(x, w)) =>
        val List(_, l, c) = sizes(tx, env): @unchecked
        val List(_, k, _) = sizes(tw, env): @unchecked
        val out = l - (k - 1) * dil
        Vector.tabulate(x.length / l * out)(i =>
          val (bb, pos, ch) = (i / (out * c), (i / c) % out, i % c)
          (0 until k).map(j => x((bb * l + pos + j * dil) * c + ch) * w(ch * k + j)).sum)
      case (Expr.SignedSqrt(_, floor), List(x)) =>
        x.map(v => math.signum(v) * math.sqrt(math.max(math.abs(v), floor.toDouble)))
      case (Expr.QRows(table, _, width, group, bits, shardRows), List(idx)) =>
        weights.rows(table, idx.map(_.toInt), width, group, bits, shardRows)
      case (Expr.DecayGate(_, ta, _), List(al, a, dt)) =>
        val h = sizes(ta, env).last
        a.indices.map { i =>
          val z = a(i) + dt(i % h)
          val softplus = if z > 30 then z else math.log1p(math.exp(z))
          math.exp(-math.exp(al(i % h)) * softplus) }.toVector
      case (Expr.Normalize(tx, eps), List(x)) =>
        val d = sizes(tx, env).last
        rows(x, d).flatMap { r => val s = 1.0 / math.sqrt(r.map(v => v * v).sum / d + eps); r.map(_ * s) }
      case (Expr.SiluGate(_, _, _), List(_, g, x)) => g.zip(x).map((a, b) => a / (1.0 + math.exp(-a)) * b)
      case (Expr.DeltaRule(tq, tk, tv, _, _, _), List(q, k, v, g, b, s)) =>
        delta(sizes(tq, env), sizes(tk, env), sizes(tv, env), q, k, v, g, b, s)._1
      case (Expr.DeltaState(tq, tk, tv, _, _, _), List(q, k, v, g, b, s)) =>
        delta(sizes(tq, env), sizes(tk, env), sizes(tv, env), q, k, v, g, b, s)._2
      case (Expr.Attention(tq, tk, _, scale, causal), List(q, k, v)) =>
        val List(_, h, n, d) = sizes(tq, env): @unchecked
        val List(_, hk, t, _) = sizes(tk, env): @unchecked
        val group = h / hk
        Vector.tabulate(h * n * d) { i =>
          val (hd, pos, j) = (i / (n * d), (i / d) % n, i % d)
          val kv = hd / group
          val limit = if causal then pos + (t - n) else t - 1
          val scores = (0 to limit).map { s =>
            var acc = 0.0
            var c = 0
            while c < d do { acc += q((hd * n + pos) * d + c) * k((kv * t + s) * d + c); c += 1 }
            acc * scale }
          val mx = scores.max
          val ex = scores.map(sc => math.exp(sc - mx))
          val z = ex.sum
          ex.indices.map(s => ex(s) / z * v((kv * t + s) * d + j)).sum }
      case (Expr.RopeRows(tx, offsets, base, dims), List(x)) =>
        val List(_, h, n, d) = sizes(tx, env): @unchecked
        val rd = if dims == 0 then d else dims
        val half = rd / 2
        Vector.tabulate(x.length) { i =>
          val (hd, pos, j) = (i / (n * d), (i / d) % n, i % d)
          val base0 = (hd * n + pos) * d
          if j >= rd then x(i)
          else
            val jj = j % half
            val theta = (offsets(hd / h) + pos) * math.pow(base.toDouble, -2.0 * jj / rd)
            val (c, s) = (math.cos(theta), math.sin(theta))
            val (x1, x2) = (x(base0 + jj), x(base0 + jj + half))
            if j < half then x1 * c - x2 * s else x1 * s + x2 * c }
      case (Expr.WriteRows(td, _, pos), List(dst, src)) =>
        val List(b, hk, cap, d) = sizes(td, env): @unchecked
        val out = dst.toArray
        for r <- 0 until b; h <- 0 until hk; j <- 0 until d do
          out(((r * hk + h) * cap + pos(r)) * d + j) = src((r * hk + h) * d + j)
        out.toVector
      case (Expr.AttendRows(tq, tk, _, scale, lens), List(q, k, v)) =>
        val List(_, h, _, d) = sizes(tq, env): @unchecked
        val List(_, hk, t, _) = sizes(tk, env): @unchecked
        val group = h / hk
        Vector.tabulate(q.length) { i =>
          val (hd, j) = (i / d, i % d)
          val (b, head) = (hd / h, hd % h)
          val kv = b * hk + head / group
          val scores = (0 until lens(b)).map { s =>
            var acc = 0.0
            var c = 0
            while c < d do { acc += q(hd * d + c) * k((kv * t + s) * d + c); c += 1 }
            acc * scale }
          val mx = scores.max
          val ex = scores.map(sc => math.exp(sc - mx))
          val z = ex.sum
          ex.indices.map(s => ex(s) / z * v((kv * t + s) * d + j)).sum }
      case (Expr.AttentionMask(tq, tk, _, scale, _), List(q, k, v, mask)) =>
        val List(_, h, n, d) = sizes(tq, env): @unchecked
        val List(_, hk, t, _) = sizes(tk, env): @unchecked
        val group = h / hk
        Vector.tabulate(h * n * d) { i =>
          val (hd, pos, j) = (i / (n * d), (i / d) % n, i % d)
          val kv = hd / group
          val seen = (0 until t).filter(s => mask(pos * t + s) > 0.5)
          val scores = seen.map { s =>
            var acc = 0.0
            var c = 0
            while c < d do { acc += q((hd * n + pos) * d + c) * k((kv * t + s) * d + c); c += 1 }
            acc * scale }
          val mx = scores.max
          val ex = scores.map(sc => math.exp(sc - mx))
          val z = ex.sum
          ex.indices.map(s => ex(s) / z * v((kv * t + seen(s)) * d + j)).sum }
      case (Expr.BlockMask(tp, _, ratio, len), List(picked, bounds)) =>
        val List(_, n, b) = sizes(tp, env): @unchecked
        Vector.tabulate(n * len) { i =>
          val (j, t) = (i / len, i % len)
          val (end, lo, sparse) = (bounds(j * 3), bounds(j * 3 + 1), bounds(j * 3 + 2))
          val causal = t < end
          val attend =
            if sparse == 0.0 then causal
            else (t < b * ratio && picked(j * b + t / ratio) > 0.5) || (causal && t >= lo)
          if attend then 1.0 else 0.0 }
      case (Expr.Take(tx, _, axis), List(x, idx)) =>
        val ds = sizes(tx, env)
        val (outer, n, inner) = (ds.take(axis).product, ds(axis), ds.drop(axis + 1).product)
        Vector.tabulate(outer * idx.length * inner) { o =>
          val (a, rest) = (o / (idx.length * inner), o % (idx.length * inner))
          x((a * n + idx(rest / inner).toInt) * inner + rest % inner) }
      case (Expr.ArgMax(tx), List(x)) =>
        val d = sizes(tx, env).last
        rows(x, d).map(row => row.indexOf(row.max).toDouble)
      case (Expr.Sample(tx, temperature, _, _, _), List(x)) =>
        if temperature > 0 then throw new UnsupportedOperationException(
          "sampling with a temperature has no exact reference: its meaning is a distribution, checked by frequencies")
        val d = sizes(tx, env).last
        rows(x, d).map(row => row.indexOf(row.max).toDouble)
      case _ => throw new IllegalStateException(s"a node $e with ${in.length} inputs")

  /** the gated delta rule by plain loops: (y [n, Hv, Dv], the state [Hv, Dv, Dk] after the last position) */
  private def delta(qs: List[Int], ks: List[Int], vs: List[Int], q: Vector[Double], k: Vector[Double],
      v: Vector[Double], g: Vector[Double], beta: Vector[Double], state0: Vector[Double]): (Vector[Double], Vector[Double]) =
    val List(bn, n, hk, dk) = qs: @unchecked
    val List(_, _, hv, dv) = vs: @unchecked
    val state = state0.toArray
    val y = new Array[Double](bn * n * hv * dv)
    // each of the bn sequences has its own state [Hv, Dv, Dk]
    for bb <- 0 until bn; t <- 0 until n; h <- 0 until hv do
      val hkIdx = h / (hv / hk)
      val kOff = ((bb * n + t) * hk + hkIdx) * dk
      val sOff = (bb * hv + h) * dv * dk
      val gOff = (bb * n + t) * hv + h
      for i <- 0 until dv do
        var mem = 0.0
        for j <- 0 until dk do
          state(sOff + i * dk + j) *= g(gOff)
          mem += state(sOff + i * dk + j) * k(kOff + j)
        val delta = (v(gOff * dv + i) - mem) * beta(gOff)
        var out = 0.0
        for j <- 0 until dk do
          state(sOff + i * dk + j) += k(kOff + j) * delta
          out += state(sOff + i * dk + j) * q(kOff + j)
        y(gOff * dv + i) = out
    (y.toVector, state.toVector)

  /** an elementwise op over two arrays of equal rank, a dimension of 1 repeated */
  private def bcast(da: List[Int], db: List[Int], a: Vector[Double], b: Vector[Double])(f: (Double, Double) => Double)
      : Vector[Double] =
    if da == db then a.zip(b).map(f.tupled)
    else
      val out = da.zip(db).map((x, y) => math.max(x, y))
      val (so, sa, sb) = (strides(out), strides(da), strides(db))
      Vector.tabulate(out.product) { i =>
        val idx = so.zip(out).map((s, d) => (i / s) % d)
        val ia = idx.indices.map(p => if da(p) == 1 then 0 else idx(p) * sa(p)).sum
        val ib = idx.indices.map(p => if db(p) == 1 then 0 else idx(p) * sb(p)).sum
        f(a(ia), b(ib)) }

  private def rows(x: Vector[Double], d: Int): Vector[Vector[Double]] =
    Vector.tabulate(x.length / d)(r => x.slice(r * d, (r + 1) * d))

  /** weights [n, k*bits/32] (u32 words, `32/bits` values each, the lowest bits first), scales and biases [n, k/group]:
   * value = scale * q + bias, the group along the input axis — MLX's affine quantization */
  def dequant(w: Vector[Double], s: Vector[Double], b: Vector[Double], n: Int, k: Int, group: Int, bits: Int)
      : Vector[Double] =
    val per = 32 / bits
    val mask = (1L << bits) - 1
    val wordsPerRow = k / per
    val groups = k / group
    Vector.tabulate(n * k) { i =>
      val (r, c) = (i / k, i % k)
      val word = w(r * wordsPerRow + c / per).toLong
      val q = (word >> (bits * (c % per))) & mask
      s(r * groups + c / group) * q + b(r * groups + c / group) }
