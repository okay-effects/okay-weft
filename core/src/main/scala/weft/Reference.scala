package weft

/** the meaning of each operation: float arithmetic over row-major vectors. Exact in the sense of the SPEC §9: this is
 * the oracle every kernel is checked against, so it favours being obviously right over being fast. */
object Reference:
  private def dims(t: T, env: Map[String, Long]): List[Int] =
    t.shape.bind(env).concrete match
      case Some(ds) => ds.map(_.toInt)
      case None => throw new IllegalArgumentException(s"shape ${t.shape} has a dimension not bound in $env")

  def eval(e: Expr, in: List[Vector[Float]], env: Map[String, Long]): Vector[Float] = (e, in) match
    case (Expr.Const(data, _), _) => data
    case (Expr.Add(_, _), List(a, b)) => a.zip(b).map(_ + _)
    case (Expr.Mul(_, _), List(a, b)) => a.zip(b).map(_ * _)
    case (Expr.MatMul(ta, tb), List(a, b)) =>
      val List(m, k) = dims(ta, env): @unchecked
      val List(_, n) = dims(tb, env): @unchecked
      Vector.tabulate(m * n) { i =>
        val (r, c) = (i / n, i % n)
        var s = 0.0f
        var j = 0
        while j < k do { s += a(r * k + j) * b(j * n + c); j += 1 }
        s }
    case (Expr.Softmax(t), List(x)) =>
      val List(m, d) = dims(t, env): @unchecked
      Vector.tabulate(m)(r => x.slice(r * d, (r + 1) * d)).flatMap { row =>
        val mx = row.max
        val ex = row.map(v => math.exp((v - mx).toDouble).toFloat)
        val s = ex.sum
        ex.map(_ / s) }
    case (Expr.RmsNorm(t, _, eps), List(x, w)) =>
      val List(m, d) = dims(t, env): @unchecked
      Vector.tabulate(m)(r => x.slice(r * d, (r + 1) * d)).flatMap { row =>
        val scale = (1.0 / math.sqrt(row.map(v => v.toDouble * v).sum / d + eps)).toFloat
        row.zip(w).map((v, g) => v * scale * g) }
    case (Expr.Silu(_), List(x)) => x.map(v => (v / (1.0 + math.exp(-v.toDouble))).toFloat)
    case _ => throw new IllegalStateException(s"a node $e with ${in.length} inputs")
