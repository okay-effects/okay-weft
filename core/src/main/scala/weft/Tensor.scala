package weft

import okay.scala3.*
import okay.scala3.std.*

/** THE TENSOR EFFECT (SPEC §3, §4): what a model asks for. `Node` adds an operation to the graph and answers its
 * VALUE (a typed node, not data); `Read` forces the data. The effect is the whole interface between a model and
 * whatever computes it: a handler gives it meaning (the reference handler below; kernels, later). */
enum Tensor[X]:
  case Node(e: Expr, ty: Ty) extends Tensor[T]
  case Read(t: T) extends Tensor[Vector[Float]]

/** the words of the effect: each checks the shape rule of its operation before it asks, so the effect only ever
 * carries well-typed nodes and a program that does not fit is refused (`Throws % ShapeError`), not run */
object Tensor:
  private def node[R[_]](e: Expr)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    Expr.infer(e) match
      case Left(err) => Throws.raise[ShapeError, R](err)
      case Right(ty) => perform[Tensor](Node(e, ty))

  def const[R[_]](shape: Shape, data: Float*)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.Const(data.toVector, shape))
  def add[R[_]](a: T, b: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.Add(a, b))
  def mul[R[_]](a: T, b: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.Mul(a, b))
  def matmul[R[_]](a: T, b: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.MatMul(a, b))
  def softmax[R[_]](x: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.Softmax(x))
  def rmsNorm[R[_]](x: T, weight: T, eps: Float = 1e-6f)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.RmsNorm(x, weight, eps))
  def silu[R[_]](x: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.Silu(x))

  /** forces a value: the data, row-major */
  def read[R[_]](t: T)(using In[Tensor, R]): Vector[Float] ! R = perform[Tensor](Read(t))

  /** THE REFERENCE HANDLER (SPEC §9): the meaning of every operation, in plain Scala on one thread, slow and exact.
   * It builds the graph lazily and computes a node only when a program reads it (or something it needs), once.
   * `dims` binds the names of symbolic dimensions; a read of a node whose shape still has an unbound name is a
   * mistake of whoever runs the program and is refused with an `IllegalArgumentException`. */
  def reference[R[_], Rest[_], A](dims: Map[String, Long] = Map.empty)(p: A ! R)(using Split[Tensor, R, Rest])
      : A ! Rest = referenceGraph[R, Rest, A](dims)(p).map(_._2)

  /** the same, and the graph it ended with: what was asked and what was computed */
  def referenceGraph[R[_], Rest[_], A](dims: Map[String, Long] = Map.empty)(p: A ! R)(using Split[Tensor, R, Rest])
      : (Graph, A) ! Rest =
    handle(p, Handler.stateful[Tensor, Rest, A, (Graph, A), Graph](Graph.empty(dims))((g, a) => pure((g, a)))(
      [X] => (op: Tensor[X], cell: Cell[Graph]) => op match
        case Node(e, ty) =>
          val g = cell.get
          cell.set(g.add(e))
          T(g.size, ty)
        case Read(t) =>
          val (g, data) = Graph.force(cell.get, t.id)
          cell.set(g)
          data))
