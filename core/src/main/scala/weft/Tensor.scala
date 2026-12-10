package weft

import okay.scala3.*
import okay.scala3.std.*

/** THE TENSOR EFFECT (SPEC §3, §4): what a model asks for. `Node` adds an operation to the graph and answers its
 * VALUE (a typed node, not data); `Read` forces the data; `Sweep` says which values the program still needs, so a
 * backend may free the rest. The effect is the whole interface between a model and whatever computes it: a
 * handler gives it meaning (the reference backend; MLX; kernels, later). */
enum Tensor[X]:
  case Node(e: Expr, ty: Ty) extends Tensor[T]
  case Read(t: T) extends Tensor[Vector[Float]]
  case ReadInts(t: T) extends Tensor[Vector[Int]]
  case Sweep(keep: List[T]) extends Tensor[Unit]
  case Save(path: String, named: List[(String, T)]) extends Tensor[Unit]
  case Load(path: String) extends Tensor[List[(String, T)]]

/** what computes a program's tensors. A backend is a resource: built by the host at the entry point, never by a
 * program. A value `sweep` did not keep is dead: asking a backend for it is a mistake of the program. */
trait Backend:
  def node(e: Expr, ty: Ty): T
  def read(t: T): Vector[Float]
  def readInts(t: T): Vector[Int]
  def sweep(keep: List[T]): Unit
  /** the values into a file, by name; a file's tensors as values (a state kept on the disk) */
  def save(path: String, named: List[(String, T)]): Unit = throw new UnsupportedOperationException("this backend does not save tensors")
  def load(path: String): List[(String, T)] = throw new UnsupportedOperationException("this backend does not load tensors")

/** the words of the effect: each checks the shape rule of its operation before it asks, so the effect only ever
 * carries well-typed nodes and a program that does not fit is refused (`Throws % ShapeError`), not run */
object Tensor:
  private def node[R[_]](e: Expr)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    Expr.infer(e) match
      case Left(err) => Throws.raise[ShapeError, R](err)
      case Right(ty) => perform[Tensor](Node(e, ty))

  type Ctx[R[_]] = (In[Tensor, R], In[Throws % ShapeError, R])

  def const[R[_]](shape: Shape, data: Float*)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.Const(data.toVector, shape))
  def ids[R[_]](shape: Shape, data: Int*)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.Ids(data.toVector, shape))
  def zeros[R[_]](ty: Ty)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.Zeros(ty))
  def weight[R[_]](name: String, ty: Ty)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.Weight(name, ty))
  /** the tensors `names` stacked along a new axis 0 (a layer's experts the files keep apart) */
  def weightStack[R[_]](names: Vector[String], one: Ty)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.WeightStack(names, one))
  /** rows `from` until `to` of a weight (a fused projection's part) */
  def weightRows[R[_]](name: String, full: Ty, from: Int, to: Int)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.WeightRows(name, full, from, to))
  /** a norm weight as Qwen4 has it: 1 + w in float32 (`Expr.CentredWeight`) */
  def centred[R[_]](name: String, ty: Ty)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.CentredWeight(name, ty))
  def add[R[_]](a: T, b: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.Add(a, b))
  def mul[R[_]](a: T, b: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.Mul(a, b))
  def gelu[R[_]](x: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.GeluApprox(x))
  def silu[R[_]](x: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.Silu(x))
  def relu[R[_]](x: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.Relu(x))
  def softmax[R[_]](x: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.Softmax(x))
  def rmsNorm[R[_]](x: T, weight: T, eps: Float = 1e-6f)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.RmsNorm(x, weight, eps))
  def matmul[R[_]](a: T, b: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.MatMul(a, b))
  def qmatmul[R[_]](x: T, w: T, scales: T, biases: T, group: Int, bits: Int)(
    using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.QMatMul(x, w, scales, biases, group, bits))
  def embed[R[_]](ids: T, w: T, scales: T, biases: T, group: Int, bits: Int)(
    using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.Embed(ids, w, scales, biases, group, bits))
  def reshape[R[_]](x: T, shape: Shape)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.Reshape(x, shape))
  def transpose[R[_]](x: T, perm: Int*)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.Transpose(x, perm.toList))
  def slice[R[_]](x: T, start: List[Int], stop: List[Int])(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.Slice(x, start, stop))
  def concat[R[_]](xs: List[T], axis: Int)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.Concat(xs, axis))
  def sliceUpdate[R[_]](dst: T, update: T, start: List[Int])(using In[Tensor, R], In[Throws % ShapeError, R])
      : T ! R = node[R](Expr.SliceUpdate(dst, update, start))
  def rope[R[_]](x: T, offset: Int, base: Float, dims: Int = 0, scale: Float = 1f, freqs: Vector[Float] = Vector.empty,
      mscale: Float = 1f)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.Rope(x, offset, base, dims, scale, freqs, mscale))
  def attentionMask[R[_]](q: T, k: T, v: T, scale: Float, mask: T)(using In[Tensor, R], In[Throws % ShapeError, R])
      : T ! R = node[R](Expr.AttentionMask(q, k, v, scale, mask))
  def blockMask[R[_]](picked: T, bounds: T, ratio: Int, len: Int)(using In[Tensor, R], In[Throws % ShapeError, R])
      : T ! R = node[R](Expr.BlockMask(picked, bounds, ratio, len))
  def take[R[_]](x: T, idx: T, axis: Int)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.Take(x, idx, axis))
  def sigmoid[R[_]](x: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.Sigmoid(x))
  def scale[R[_]](x: T, by: Float)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.Scale(x, by))
  def div[R[_]](a: T, b: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.Div(a, b))
  def sum[R[_]](x: T, axis: Int, keep: Boolean = false)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.Sum(x, axis, keep))
  /** 1 + alpha for each expert of the stack `experts` in a hot slot now, 1 else: [1, 1, E] (see `Expr.Resident`) */
  def resident[R[_]](experts: T, alpha: Float)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.Resident(experts, alpha))
  def topK[R[_]](x: T, k: Int)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.TopK(x, k))
  def takeAlong[R[_]](x: T, idx: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.TakeAlong(x, idx))
  def gatherQMatMul[R[_]](x: T, w: T, scales: T, biases: T, idx: T, group: Int, bits: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.GatherQMatMul(x, w, scales, biases, idx, group, bits))
  def cast[R[_]](x: T, to: DType)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.Cast(x, to))
  def conv1d[R[_]](x: T, w: T, dilation: Int = 1)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.Conv1d(x, w, dilation))
  def signedSqrt[R[_]](x: T, floor: Float)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.SignedSqrt(x, floor))
  /** rows of a table that stays on its tier, dequantized: [idx.., width] bf16 (`Expr.QRows`) */
  def qRows[R[_]](table: String, idx: T, width: Int, group: Int, bits: Int, shardRows: Int)(
      using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.QRows(table, idx, width, group, bits, shardRows))
  def decayGate[R[_]](aLog: T, a: T, dtBias: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.DecayGate(aLog, a, dtBias))
  def normalize[R[_]](x: T, eps: Float)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.Normalize(x, eps))
  def siluGate[R[_]](h: T, gate: T, x: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.SiluGate(h, gate, x))
  /** the gated delta rule: its output y and the state after the last position (SPEC §15.3) */
  def deltaRule[R[_]](q: T, k: T, v: T, g: T, beta: T, state: T)(using In[Tensor, R], In[Throws % ShapeError, R])
      : (T, T) ! R =
    for y <- node[R](Expr.DeltaRule(q, k, v, g, beta, state)); s <- node[R](Expr.DeltaState(q, k, v, g, beta, state))
    yield (y, s)
  /** RoPE of B rows, row b from position `offsets(b)` (SPEC §16.2) */
  def ropeRows[R[_]](x: T, offsets: List[Int], base: Float, dims: Int = 0)(
      using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.RopeRows(x, offsets, base, dims))
  /** dst [B, Hkv, cap, D] with row b of src written at position `pos(b)` */
  def writeRows[R[_]](dst: T, src: T, pos: List[Int])(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    node[R](Expr.WriteRows(dst, src, pos))
  /** attention of B rows, row b over the first `lens(b)` positions of its keys and values */
  def attendRows[R[_]](q: T, k: T, v: T, scale: Float, lens: List[Int])(
      using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.AttendRows(q, k, v, scale, lens))
  def attention[R[_]](q: T, k: T, v: T, scale: Float, causal: Boolean)(
    using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.Attention(q, k, v, scale, causal))
  def argmax[R[_]](x: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.ArgMax(x))
  def sample[R[_]](x: T, temperature: Float, topK: Int, topP: Float, seed: Int)(
    using In[Tensor, R], In[Throws % ShapeError, R]): T ! R = node[R](Expr.Sample(x, temperature, topK, topP, seed))

  /** forces a value: the data, row-major */
  def read[R[_]](t: T)(using In[Tensor, R]): Vector[Float] ! R = perform[Tensor](Read(t))
  def readInts[R[_]](t: T)(using In[Tensor, R]): Vector[Int] ! R = perform[Tensor](ReadInts(t))
  /** the program needs these values from now on and no others (from the nodes it made before this) */
  def sweep[R[_]](keep: T*)(using In[Tensor, R]): Unit ! R = perform[Tensor](Sweep(keep.toList))
  /** the values to a file (safetensors), and back: a state kept on the disk comes back as values the program can use */
  def save[R[_]](path: String, named: List[(String, T)])(using In[Tensor, R]): Unit ! R = perform[Tensor](Save(path, named))
  def load[R[_]](path: String)(using In[Tensor, R]): List[(String, T)] ! R = perform[Tensor](Load(path))

  /** THE HANDLER OF A BACKEND: every operation answered by `b`, in place */
  def handler[R[_], Rest[_], A](b: Backend)(p: A ! R)(using Split[Tensor, R, Rest]): A ! Rest =
    handle(p, Handler.tail[Tensor, Rest, A, A](a => pure(a))(
      [X] => (op: Tensor[X]) => op match
        case Node(e, ty) => b.node(e, ty)
        case Read(t) => b.read(t)
        case ReadInts(t) => b.readInts(t)
        case Sweep(keep) => b.sweep(keep)
        case Save(path, named) => b.save(path, named)
        case Load(path) => b.load(path)))

  /** THE REFERENCE HANDLER (SPEC §9): `ReferenceBackend` over the weights given */
  def reference[R[_], Rest[_], A](dims: Map[String, Long] = Map.empty, weights: WeightSource = WeightSource.none)(
      p: A ! R)(using Split[Tensor, R, Rest]): A ! Rest =
    handler[R, Rest, A](ReferenceBackend(dims, weights))(p)

/** THE REFERENCE BACKEND (SPEC §9): the meaning of every operation in plain Scala on one thread, slow and exact. It
 * builds the graph lazily and computes a node only when something reads it (or needs it), once. `dims` binds the
 * names of symbolic dimensions; a read of a node whose shape still has an unbound name is a mistake of whoever runs
 * the program and is refused with an `IllegalArgumentException`. */
final class ReferenceBackend(dims: Map[String, Long] = Map.empty, weights: WeightSource = WeightSource.none)
    extends Backend:
  private var g = Graph.empty(dims, weights)
  /** what was asked and what was computed: a measure for tests */
  def graph: Graph = g
  def node(e: Expr, ty: Ty): T =
    g = g.add(e)
    T(g.size - 1, ty)
  private def force(t: T): Vector[Double] =
    val (g1, v) = Graph.force(g, t.id)
    g = g1
    v
  def read(t: T): Vector[Float] = force(t).map(_.toFloat)
  def readInts(t: T): Vector[Int] = force(t).map(_.toInt)
  def sweep(keep: List[T]): Unit = ()
