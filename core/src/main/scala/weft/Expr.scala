package weft

/** the scalar types the core knows (SPEC §2); a library declares the others */
enum DType:
  case F32, I32

/** the type of a tensor: its dtype and shape */
final case class Ty(dtype: DType, shape: Shape)

/** a tensor VALUE of a program: a node of the graph being built, with its type. Nothing is computed until a program
 * asks to read it (SPEC §4). */
final case class T(id: Int, ty: Ty):
  def shape: Shape = ty.shape

/** why a program was refused before anything ran */
final case class ShapeError(message: String)

/** a node of the graph: data, not code. The inputs are values of the program. */
enum Expr:
  case Const(data: Vector[Float], shape: Shape)
  case Add(a: T, b: T)
  case Mul(a: T, b: T)
  case MatMul(a: T, b: T)
  case Softmax(x: T)                         // over the last axis of a matrix
  case RmsNorm(x: T, weight: T, eps: Float)  // x: [M x D], weight: [D]
  case Silu(x: T)

object Expr:
  /** the type of a node, or why its inputs do not fit: the shape rules of the operations (checked at build time) */
  def infer(e: Expr): Either[ShapeError, Ty] = e match
    case Const(data, shape) =>
      shape.concrete match
        case Some(ds) if ds.product == data.length.toLong => Right(Ty(DType.F32, shape))
        case Some(ds) => Left(ShapeError(s"a constant of ${data.length} numbers is not of shape $shape"))
        case None => Left(ShapeError(s"a constant needs a concrete shape, not $shape"))
    case Add(a, b) => same("add", a, b)
    case Mul(a, b) => same("mul", a, b)
    case MatMul(a, b) =>
      (a.shape.dims, b.shape.dims) match
        case (List(m, k1), List(k2, n)) if a.ty.dtype == b.ty.dtype && k1 == k2 => Right(Ty(a.ty.dtype, Shape(m, n)))
        case (List(_, k1), List(k2, _)) if k1 != k2 =>
          Left(ShapeError(s"matmul: ${a.shape} . ${b.shape}: $k1 is not $k2"))
        case _ => Left(ShapeError(s"matmul needs two matrices of one dtype, not ${a.shape} . ${b.shape}"))
    case Softmax(x) =>
      if x.shape.rank == 2 then Right(x.ty) else Left(ShapeError(s"softmax needs a matrix, not ${x.shape}"))
    case RmsNorm(x, w, _) =>
      (x.shape.dims, w.shape.dims) match
        case (List(_, d1), List(d2)) if d1 == d2 => Right(x.ty)
        case _ => Left(ShapeError(s"rmsnorm: ${x.shape} with weight ${w.shape}"))
    case Silu(x) => Right(x.ty)

  private def same(op: String, a: T, b: T): Either[ShapeError, Ty] =
    if a.ty == b.ty then Right(a.ty) else Left(ShapeError(s"$op: ${a.shape} and ${b.shape} differ"))
