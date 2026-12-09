package weft.models

import okay.scala3.*
import okay.scala3.std.*
import weft.*

/** A LoRA ADAPTER (mlx-scala's `Lora`, trained by okay-forge) on a projection: `y = base(x) + (x·A)·B · scale`, A
 * [in, r], B [r, out]. The file is safetensors, `<layer>.<proj>.a` and `.b`, metadata `rank` and `alpha` (scale =
 * alpha / rank). Its tensors are the model's weights under the name `lora.<layer>.<proj>.a`: a program asks for them
 * like any other weight, and the projections that have an adapter carry it. */
final case class LoraW(a: T, b: T, scale: Float)

object Adapter:
  private val Plain = """^(?:language_model\.)?model\.layers\.(\d+)\.(?:self_attn|linear_attn|mlp)\.(q|k|v|o|out|gate|up|down)_proj$""".r
  private val Shared = """^(?:language_model\.)?model\.layers\.(\d+)\.mlp\.shared_expert\.(gate|up|down)_proj$""".r
  private val Switch = """^(?:language_model\.)?model\.layers\.(\d+)\.(?:mlp|block_sparse_moe)\.switch_mlp\.(gate|up|down)_proj$""".r

  /** the adapter's name for the projection whose weights are `prefix.*`: `<layer>.<proj>`; the shared expert's
   * `<layer>.shared.<proj>`; the routed experts' `<layer>.switch.<proj>` (A [E, in, r], B [E, r, out]: one pair an
   * expert). A fused projection (Phi's qkv, gate_up) has the names of its parts: the same adapter serves a model
   * whether its files fuse them or not */
  def key(prefix: String): Option[String] = prefix match
    case Plain(i, p) => Some(s"$i.$p")
    case Shared(i, p) => Some(s"$i.shared.$p")
    case Switch(i, p) => Some(s"$i.switch.$p")
    case _ => None

  /** `l` with the adapter's A and B when the catalog has them for this projection */
  def attach[R[_]](cat: Catalog, prefix: String, l: QLinear)(
      using In[Tensor, R], In[Throws % ShapeError, R]): QLinear ! R =
    key(prefix).filter(k => cat.ty(s"lora.$k.a").isDefined && cat.ty(s"lora.$k.b").isDefined) match
      case None => pure(l)
      case Some(k) =>
        for a <- Tensor.weight[R](s"lora.$k.a", cat.ty(s"lora.$k.a").get)
            b <- Tensor.weight[R](s"lora.$k.b", cat.ty(s"lora.$k.b").get)
        yield l.copy(lora = Some(LoraW(a, b, cat.loraScale)))

  /** the routed experts' output `y` [1, n, k, 1, N] of the input `x` [1, n, 1 or k, 1, K] and the picks `idx` [1, n, k],
   * with each picked expert's low-rank part added: (x·A[e])·B[e]·scale */
  def experts[R[_]](l: QLinear, x: T, idx: T, y: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    l.lora match
      case None => pure(y)
      case Some(_) =>
        // the gathered matrices are n·k copies of an expert's: a long piece goes through in slices of `chunk` tokens, so
        // the peak is a slice's (WEFT_ADAPTER_CHUNK, 256)
        val n = idx.shape.dims(1).value.get.toInt
        if n <= chunk then expertsOf[R](l, x, idx, y)
        else
          val starts = (0 until n by chunk).toList
          def cut(t: T, a: Int, b: Int): T ! R =
            val d = t.shape.dims.map(_.value.get.toInt)
            Tensor.slice[R](t, d.indices.map(i => if i == 1 then a else 0).toList,
              d.indices.map(i => if i == 1 then b else d(i)).toList)
          starts.foldLeft(pure(Vector.empty[T]): Vector[T] ! R) { (acc, a) =>
            val b = math.min(a + chunk, n)
            for
              done <- acc
              xs <- if x.shape.dims(1).value.contains(1L) then pure(x) else cut(x, a, b)
              is <- cut(idx, a, b)
              ys <- cut(y, a, b)
              o <- expertsOf[R](l, xs, is, ys)
            yield done :+ o
          }.flatMap(parts => Tensor.concat[R](parts.toList, 1))

  def chunk: Int = sys.env.get("WEFT_ADAPTER_CHUNK").flatMap(_.toIntOption).filter(_ > 0).getOrElse(256)

  private def expertsOf[R[_]](l: QLinear, x: T, idx: T, y: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    l.lora match
      case None => pure(y)
      case Some(w) =>
        val k = idx.shape.dims.last.value.get.toInt
        val n = idx.shape.dims(1).value.get.toInt
        for
          a0 <- Tensor.cast[R](w.a, x.ty.dtype)
          b0 <- Tensor.cast[R](w.b, x.ty.dtype)
          flat <- Tensor.reshape[R](idx, Shape(Dim.lit((n * k).toLong)))
          a1 <- Tensor.take[R](a0, flat, 0)
          b1 <- Tensor.take[R](b0, flat, 0)
          a <- Tensor.reshape[R](a1, Shape(List(Dim.lit(1L), Dim.lit(n.toLong), Dim.lit(k.toLong)) ++ a0.shape.dims.drop(1)))
          b <- Tensor.reshape[R](b1, Shape(List(Dim.lit(1L), Dim.lit(n.toLong), Dim.lit(k.toLong)) ++ b0.shape.dims.drop(1)))
          xk <- if x.shape.dims(2).value.contains(k.toLong) then pure(x) else Tensor.concat[R](List.fill(k)(x), 2)
          xa <- Tensor.matmul[R](xk, a)
          xab <- Tensor.matmul[R](xa, b)
          s <- Tensor.scale[R](xab, w.scale)
          out <- Tensor.add[R](y, s)
        yield out

  /** the projection's output `y` of the input `x`, with the adapter's low-rank part added when there is one */
  def apply[R[_]](l: QLinear, x: T, y: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    l.lora match
      case None => pure(y)
      case Some(w) =>
        for
          a0 <- Tensor.cast[R](w.a, x.ty.dtype)
          b0 <- Tensor.cast[R](w.b, x.ty.dtype)
          // a matrix of the input's rank (batch dimensions of 1)
          a <- Tensor.reshape[R](a0, Shape((List.fill(x.shape.rank - 2)(Dim.lit(1L)) ++ a0.shape.dims).toList))
          b <- Tensor.reshape[R](b0, Shape((List.fill(x.shape.rank - 2)(Dim.lit(1L)) ++ b0.shape.dims).toList))
          xa <- Tensor.matmul[R](x, a)
          xab <- Tensor.matmul[R](xa, b)
          s <- Tensor.scale[R](xab, w.scale)
          out <- Tensor.add[R](y, s)
        yield out
