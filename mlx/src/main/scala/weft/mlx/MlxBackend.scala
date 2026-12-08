package weft.mlx

import _root_.mlx.{Arr, Dtype, Mlx, Scope}
import weft.*

import java.nio.file.{Files, Path}
import scala.collection.mutable.ArrayBuffer
import scala.jdk.CollectionConverters.*

/** THE MLX BACKEND: the Tensor effect on Apple's MLX. MLX is lazy as the effect is: a node becomes an MLX array
 * (an op in MLX's graph, not yet computed) and a read evaluates it. `sweep` is where memory is given back: it
 * computes the values the program keeps and frees every other array made since, as mlx-scala's scope per layer does.
 *
 * Weights are arrays of files, loaded once and never freed by a sweep; a declared weight type that does not match
 * its file's is refused at the first ask, naming both. */
final class MlxBackend(weights: Map[String, Arr], weightScope: Scope = new Scope) extends Backend:
  Mlx.init()
  private var frame = new Scope
  private val table = ArrayBuffer.empty[Arr | Null]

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
  private def dims(t: T): List[Int] =
    t.shape.concrete.getOrElse(sys.error(s"shape ${t.shape} is not concrete")).map(_.toInt)
  private def arr(t: T): Arr = table(t.id) match
    case null => throw new IllegalStateException(s"node ${t.id} was swept: the program did not keep it")
    case a => a.nn

  def node(e: Expr, ty: Ty): T =
    given Scope = frame
    val out = e match
      case Expr.Const(data, shape) => Mlx.floats(data.toArray, dimsOf(shape)*)
      case Expr.Ids(data, shape) => Mlx.ints(data.toArray, dimsOf(shape)*)
      case Expr.Zeros(t) => Mlx.zeros(dimsOf(t.shape), dt(t.dtype))
      case Expr.Weight(name, t) => weight(name, t)
      case Expr.Add(a, b) => Mlx.add(arr(a), arr(b))
      case Expr.Mul(a, b) => Mlx.multiply(arr(a), arr(b))
      case Expr.Silu(x) => Mlx.silu(arr(x))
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
      case Expr.SliceUpdate(dst, up, start) =>
        val u = dims(up)
        Mlx.sliceUpdate(arr(dst), arr(up), start, start.zip(u).map(_ + _))
      case Expr.Rope(x, offset, base) => Mlx.rope(arr(x), dims(x).last, false, base, 1f, offset)
      case Expr.Attention(q, k, v, scale, causal) =>
        Mlx.attention(arr(q), arr(k), arr(v), scale, causal && dims(q)(2) > 1)
      case Expr.ArgMax(x) => Mlx.astype(Mlx.argmax(arr(x), -1), Dtype.Int32)
    table += out
    T(table.length - 1, ty)

  private def dimsOf(s: Shape): Seq[Int] =
    s.concrete.getOrElse(sys.error(s"shape $s is not concrete")).map(_.toInt)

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
    // a transposed array is a view over the same buffer: made contiguous first, or `toFloats` reads the buffer as stored
    Mlx.contiguous(Mlx.astype(arr(t), Dtype.Float32)).toFloats.toVector
  def readInts(t: T): Vector[Int] =
    given Scope = frame
    Mlx.contiguous(Mlx.astype(arr(t), Dtype.Int32)).toInts.toVector

  def sweep(keep: List[T]): Unit =
    val kept = keep.map(arr).distinct
    // the arrays the program keeps, computed now; then the rest of the frame is freed and the ids of it are dead
    Mlx.evalAll(kept.filter(a => !isWeight(a)))
    val next = new Scope
    val ids = keep.map(_.id).toSet
    var i = 0
    while i < table.length do
      table(i) match
        case null =>
        case a if isWeight(a) =>
        case a if ids.contains(i) => a.moveTo(next)
        case _ => table(i) = null
      i += 1
    frame.close()
    frame = next

  private val weightSet: java.util.IdentityHashMap[Arr, Unit] =
    val m = new java.util.IdentityHashMap[Arr, Unit]
    weights.values.foreach(m.put(_, ()))
    m
  private def isWeight(a: Arr | Null): Boolean = a != null && weightSet.containsKey(a)

  def close(): Unit =
    frame.close()
    weightScope.close()

object MlxBackend:
  /** the tensors of a model directory (all its .safetensors files), loaded and computed */
  def fromDirectory(dir: Path): MlxBackend =
    Mlx.init()
    val scope = new Scope
    val files = Files.list(dir).iterator.asScala.filter(_.getFileName.toString.endsWith(".safetensors")).toVector.sorted
    require(files.nonEmpty, s"$dir has no .safetensors files")
    val all = files.flatMap(f => Mlx.loadSafetensors(f.toString)(using scope)).toMap
    MlxBackend(all, scope)
