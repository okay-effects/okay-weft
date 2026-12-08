package weft

/** the graph a handler holds: the nodes in the order they were asked (a node's inputs are always earlier), the data
 * of those already computed, and how many were computed (a measure for tests: laziness is checked, not assumed) */
final case class Graph(nodes: Vector[Expr], values: Map[Int, Vector[Float]], computed: Int, dims: Map[String, Long]):
  def size: Int = nodes.length
  def add(e: Expr): Graph = copy(nodes = nodes :+ e)

object Graph:
  def empty(dims: Map[String, Long]): Graph = Graph(Vector.empty, Map.empty, 0, dims)

  /** the data of node `id`, computing what it needs that is not computed yet */
  def force(g: Graph, id: Int): (Graph, Vector[Float]) =
    g.values.get(id) match
      case Some(v) => (g, v)
      case None =>
        val e = g.nodes(id)
        val (g1, ins) = inputs(e).foldLeft((g, List.empty[(T, Vector[Float])])) { case ((acc, done), t) =>
          val (next, v) = force(acc, t.id)
          (next, done :+ ((t, v))) }
        val out = Reference.eval(e, ins.map(_._2), g1.dims)
        (g1.copy(values = g1.values.updated(id, out), computed = g1.computed + 1), out)

  private def inputs(e: Expr): List[T] = e match
    case Expr.Const(_, _) => Nil
    case Expr.Add(a, b) => List(a, b)
    case Expr.Mul(a, b) => List(a, b)
    case Expr.MatMul(a, b) => List(a, b)
    case Expr.Softmax(x) => List(x)
    case Expr.RmsNorm(x, w, _) => List(x, w)
    case Expr.Silu(x) => List(x)
