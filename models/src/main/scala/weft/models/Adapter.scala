package weft.models

import okay.scala3.*
import okay.scala3.std.*
import weft.*

import java.nio.file.Path

/** A LoRA ADAPTER (mlx-scala's `Lora`, trained by okay-forge) on a projection: `y = base(x) + (x·A)·B · scale`, A
 * [in, r], B [r, out]. The file is safetensors, `<layer>.<proj>.a` and `.b`, metadata `rank` and `alpha` (scale =
 * alpha / rank). Its tensors are the model's weights under the name `lora.<layer>.<proj>.a`: a program asks for them
 * like any other weight, and the projections that have an adapter carry it. */
final case class LoraW(a: T, b: T, scale: Float)

object Adapter:
  private val Key = """.*layers\.(\d+)\.(?:self_attn|linear_attn|mlp)\.(q|k|v|o|out|gate|up|down)_proj$""".r

  /** the adapter's name for the projection whose weights are `prefix.*`: `<layer>.<proj>` */
  def key(prefix: String): Option[String] = prefix match
    case Key(i, p) => Some(s"$i.$p")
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
