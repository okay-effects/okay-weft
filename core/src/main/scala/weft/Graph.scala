package weft

/** the graph the reference handler holds: the nodes in the order they were asked (a node's inputs are always
 * earlier), the data of those already computed, and how many were computed (a measure for tests: laziness is checked,
 * not assumed) */
final case class Graph(
    nodes: Vector[Expr], values: Map[Int, Vector[Double]], computed: Int, dims: Map[String, Long],
    weights: WeightSource):
  def size: Int = nodes.length
  def add(e: Expr): Graph = copy(nodes = nodes :+ e)

object Graph:
  def empty(dims: Map[String, Long], weights: WeightSource): Graph = Graph(Vector.empty, Map.empty, 0, dims, weights)

  /** the data of node `id`, computing what it needs that is not computed yet */
  def force(g: Graph, id: Int): (Graph, Vector[Double]) =
    g.values.get(id) match
      case Some(v) => (g, v)
      case None =>
        val e = g.nodes(id)
        val (g1, ins) = inputs(e).foldLeft((g, List.empty[Vector[Double]])) { case ((acc, done), t) =>
          val (next, v) = force(acc, t.id)
          (next, done :+ v) }
        val out = Reference.eval(e, ins, g1.dims, g1.weights)
        (g1.copy(values = g1.values.updated(id, out), computed = g1.computed + 1), out)

  def inputs(e: Expr): List[T] = e match
    case Expr.Resident(_, _) => Nil
    case Expr.Const(_, _) | Expr.Ids(_, _) | Expr.Zeros(_) | Expr.Weight(_, _) | Expr.CentredWeight(_, _) | Expr.WeightRows(_, _, _, _) | Expr.WeightStack(_, _) => Nil
    case Expr.Add(a, b) => List(a, b)
    case Expr.Mul(a, b) => List(a, b)
    case Expr.Silu(x) => List(x)
    case Expr.GeluApprox(x) => List(x)
    case Expr.Relu(x) => List(x)
    case Expr.Softmax(x) => List(x)
    case Expr.RmsNorm(x, w, _) => List(x, w)
    case Expr.MatMul(a, b) => List(a, b)
    case Expr.QMatMul(x, w, s, b, _, _) => List(x, w, s, b)
    case Expr.Embed(i, w, s, b, _, _) => List(i, w, s, b)
    case Expr.Reshape(x, _) => List(x)
    case Expr.Transpose(x, _) => List(x)
    case Expr.Slice(x, _, _) => List(x)
    case Expr.Concat(xs, _) => xs
    case Expr.SliceUpdate(d, u, _) => List(d, u)
    case Expr.Rope(x, _, _, _, _, _, _) => List(x)
    case Expr.AttentionMask(q, k, v, _, m) => List(q, k, v, m)
    case Expr.Take(x, i, _) => List(x, i)
    case Expr.BlockMask(p, b, _, _) => List(p, b)
    case Expr.Sigmoid(x) => List(x)
    case Expr.Div(a, b) => List(a, b)
    case Expr.Sum(x, _, _) => List(x)
    case Expr.TopK(x, _) => List(x)
    case Expr.TakeAlong(x, i) => List(x, i)
    case Expr.GatherQMatMul(x, w, s, b, i, _, _) => List(x, w, s, b, i)
    case Expr.Scale(x, _) => List(x)
    case Expr.Cast(x, _) => List(x)
    case Expr.Conv1d(x, w, _) => List(x, w)
    case Expr.SignedSqrt(x, _) => List(x)
    case Expr.QRows(_, idx, _, _, _, _) => List(idx)
    case Expr.DecayGate(a, b, c) => List(a, b, c)
    case Expr.Normalize(x, _) => List(x)
    case Expr.SiluGate(h, g, x) => List(h, g, x)
    case Expr.DeltaRule(q, k, v, g, b, s) => List(q, k, v, g, b, s)
    case Expr.DeltaState(q, k, v, g, b, s) => List(q, k, v, g, b, s)
    case Expr.Attention(q, k, v, _, _) => List(q, k, v)
    case Expr.RopeRows(x, _, _, _) => List(x)
    case Expr.WriteRows(d, s, _) => List(d, s)
    case Expr.AttendRows(q, k, v, _, _) => List(q, k, v)
    case Expr.ArgMax(x) => List(x)
    case Expr.Sample(x, _, _, _, _) => List(x)
